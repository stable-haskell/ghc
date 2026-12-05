#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0019 reproducible release manifest, SPDX SBOM, patch inventory, and next-GHC adapter drill.

Generates (``--write``) or verifies byte-for-byte (``--check``):

- ``docs/release/RELEASE-MANIFEST.json``
- ``docs/release/SBOM.spdx.json`` (valid SPDX 2.3)
- ``docs/release/PATCH-INVENTORY.md``
- ``docs/release/NEXT-GHC-ADAPTER-DRILL.md``

100% deterministic from tracked repository file contents: no volatile
wall-clock timestamps appear in any output (SPDX ``creationInfo.created`` is
the fixed ``1970-01-01T00:00:00Z``), and no ``git rev-parse HEAD`` value is
embedded, so ``--check`` never goes stale across commits. Every digest is
recomputed live from the tree on each run.

Usage:
  python3 scripts/build_release_manifest.py --write   # regenerate documents
  python3 scripts/build_release_manifest.py --check   # verify byte-identical
"""
from __future__ import annotations

import argparse
import base64
import copy
import hashlib
import importlib.util
import json
import re
import subprocess
import sys
import tempfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(ROOT))
sys.path.insert(0, str(ROOT / "patches" / "ghc" / "adapter"))
sys.path.insert(0, str(ROOT / "patches" / "ghc" / "jstg"))

import jstg2.canonical as jstg_canonical  # noqa: E402
import jstg2.validate as jstg_validate  # noqa: E402
import refuse as adapter_refuse  # noqa: E402  (real Goal 0002 adapter classifier)


def _load_v1_validate():
    """Load the real Goal 0003 JSTG v1 validator (``patches/ghc/jstg/validate.py``).

    Loaded from its file location so the load-bearing ``ADMITTED_FORMS``
    constant is the repository's own, never a copy.
    """
    spec = importlib.util.spec_from_file_location(
        "ghc_jstg_v1_validate", ROOT / "patches" / "ghc" / "jstg" / "validate.py"
    )
    assert spec is not None and spec.loader is not None
    module = importlib.util.module_from_spec(spec)
    sys.modules["ghc_jstg_v1_validate"] = module
    spec.loader.exec_module(module)
    return module


V1_VALIDATE = _load_v1_validate()

RELEASE_DIR = ROOT / "docs" / "release"
MANIFEST_PATH = RELEASE_DIR / "RELEASE-MANIFEST.json"
SBOM_PATH = RELEASE_DIR / "SBOM.spdx.json"
INVENTORY_PATH = RELEASE_DIR / "PATCH-INVENTORY.md"
DRILL_PATH = RELEASE_DIR / "NEXT-GHC-ADAPTER-DRILL.md"

SPEC_VERSION = "goal0019-release-v1"

RELEASE_PROFILE = {
    "profile_id": "ghc-9.14-jstg-v1-jvm25-64bit",
    "jstg_abi": "jstg-v2",
    "rts_abi": "ghcjvm-rts-v1",
    "jvm_target": "Java 25 (classfile version 69.0)",
    "machine_model": "64-bit",
    "platform_profiles": ["pure-jvm", "native-ffm-posix"],
}

NORMATIVE_ARTIFACTS = [
    "sources/manifest.json",
    "primops/PIN.json",
    "primops/implemented-names.txt",
    "primops/target_defined.json",
    "packages/status.json",
    "state/ghc-testsuite/ledger.json",
    "docs/reports/support-matrix.json",
    "docs/reports/SUPPORT-MATRIX.md",
    "DEFECTS.md",
    "LICENSE",
]

COMPONENT_DIRS = [
    "patches/ghc",
    "native-hs",
    "jvm/compiler",
    "jvm/rts",
    "packages",
    "primops",
]

SBOM_FILES = [
    "LICENSE",
    "sources/manifest.json",
    "primops/PIN.json",
    "packages/status.json",
    "docs/reports/support-matrix.json",
    "scripts/ghc_jvm.py",
    "scripts/package_surface_scanner.py",
    "scripts/generate_support_matrix.py",
]

#: Credential/key patterns for the release secret scan (M4). These literals
#: live only in this script (under ``scripts/``, never in a scanned tree) so
#: the scan cannot match its own manifest; the manifest records only pattern
#: digests, never the literals.
SECRET_RES = [
    re.compile(r"-----BEGIN [A-Z0-9 ]*PRIVATE KEY-----"),
    re.compile(r"\bghp_[A-Za-z0-9]{20,}\b"),
    re.compile(r"\bsk-[A-Za-z0-9]{20,}\b"),
    re.compile(r"\bAKIA[0-9A-Z]{16}\b"),
]

# Note [Single-pass secret scan]: every finding below contains its literal
# hint, so files lacking all hints skip the regex pass entirely while
# findings stay byte-identical. Pattern digests are hashed once at import
# instead of per finding.
_SECRET_HINTS = ("PRIVATE KEY", "ghp_", "sk-", "AKIA")
_SECRET_PATTERN_DIGESTS = tuple(
    hashlib.sha256(rx.pattern.encode("utf-8")).hexdigest()
    for rx in SECRET_RES
)

#: Release trees covered by the credential scan: every tracked file under
#: each directory is read and matched against ``SECRET_RES``. ``docs/release``
#: is deliberately excluded (MEDIUM-3): those generated documents are not a
#: tracked input tree, so staging them in the git index must not change
#: ``scanned_file_count``. The generated ``docs/release/*`` strings are
#: scanned separately in ``validate_release_bundle``.
SECRET_SCAN_DIRS = [
    "patches/ghc",
    "native-hs",
    "jvm/compiler",
    "jvm/rts",
    "packages",
    "primops",
    "docs/reports",
]

SPDX_VERSION = "SPDX-2.3"
SPDX_DATA_LICENSE = "CC0-1.0"
SPDX_ID = "SPDXRef-DOCUMENT"
SPDX_NAME = "ghc-jvm-release-sbom"
SPDX_NAMESPACE_BASE = "https://zw3rk.com/spdx/ghc-jvm/goal0019-release-v1"
SPDX_CREATED = "1970-01-01T00:00:00Z"
SPDX_LICENSE_LIST_VERSION = "3.25"
SPDX_CREATORS = [
    "Organization: zw3rk pte. ltd.",
    "Person: Moritz Angermann (moritz@zw3rk.com)",
    "Tool: scripts/build_release_manifest.py",
]

PATCH_OWNER = "Moritz Angermann <moritz@zw3rk.com>"
PATCH_VERSION_SCOPE = "ghc-9.14"

#: SBOM release-toolchain packages (M3): the eight pinned inputs named for
#: the Goal 0019 SBOM, with "happy" covering both the happy executable and
#: its library, plus the Bouncy Castle provider parsed from
#: ``nix/bcprov-1.83.nix``. Stage-1-only accumulations (hsc2hs-src,
#: hackage-security-src, hpc-bin-src, hpc-0.7.0.2, cabal-index-state,
#: empty-01-index-stamp) stay pinned with live bindings under
#: ``pinned_sources``; they are not separate release artifacts.
SBOM_SOURCE_IDS = [
    "ghc-src",
    "bootstrap-ghc",
    "cabal-src",
    "happy-lib-2.1.7",
    "happy-2.1.7",
    "alex-3.5.4.0",
    "jdk25",
    "jdk-classfile-api",
    "nixpkgs",
]

#: Truthful suppliers per pinned source. Only ``ghc-jvm`` itself is supplied
#: by a person; upstream packages name their upstream organization, and
#: Hackage packages whose author organization is not asserted in this
#: repository use the SPDX ``NOASSERTION`` value rather than an invented one.
SBOM_SUPPLIERS = {
    "ghc-src": "Organization: The Glasgow Haskell Compiler Team (stable-haskell fork)",
    "bootstrap-ghc": "Organization: The Glasgow Haskell Compiler Team",
    "cabal-src": "Organization: Stable Haskell",
    "happy-lib-2.1.7": "NOASSERTION",
    "happy-2.1.7": "NOASSERTION",
    "alex-3.5.4.0": "NOASSERTION",
    "jdk25": "Organization: Eclipse Adoptium",
    "jdk-classfile-api": "Organization: Eclipse Adoptium",
    "nixpkgs": "Organization: NixOS Foundation",
    "bouncycastle-bcprov": "Organization: The Legion of the Bouncy Castle Inc.",
}

#: Sources pinned via a ``nixpkgs#attribute`` selector (or a standard
#: profile tag such as ``jdk-25-standard``) carry no standalone archive
#: hash of their own: the ``nar_hash`` on those ``sources/manifest.json``
#: entries is the enclosing ``nixpkgs`` source-tree NAR hash, so attaching
#: it as a per-package ``SHA256`` checksum would duplicate ``nixpkgs``'s
#: hash. These three packages therefore omit ``checksums`` and state their
#: provenance truthfully in ``sourceInfo`` instead (MEDIUM-2).
SBOM_NIXPKGS_ATTR_SOURCE_IDS = frozenset(
    {"bootstrap-ghc", "jdk25", "jdk-classfile-api"}
)

SBOM_SPDX_IDS_WITHOUT_CHECKSUMS = frozenset(
    f"SPDXRef-Package-{source_id}" for source_id in SBOM_NIXPKGS_ATTR_SOURCE_IDS
)


def normalize_spdx_license(declared: object) -> object:
    """Normalize a ``sources/manifest.json`` license to valid SPDX 2.3 (LOW-3).

    ``GPL-2.0-with-classpath-exception`` is not a valid SPDX 2.3 license
    expression; the GNU Classpath exception is expressed as
    ``GPL-2.0-only WITH Classpath-exception-2.0``.
    """
    if declared == "GPL-2.0-with-classpath-exception":
        return "GPL-2.0-only WITH Classpath-exception-2.0"
    return declared


def sbom_download_location(source: dict) -> str:
    """Truthful SPDX ``downloadLocation`` for one pinned source (MEDIUM-2).

    Only ``https://`` and ``git+https://`` origins are real download
    locations; ``nixpkgs#attribute`` selectors and standard profile tags
    (``jdk-25-standard``) are not URLs, so they get ``NOASSERTION``.
    """
    origin = source.get("origin") or ""
    if origin.startswith("https://") or origin.startswith("git+https://"):
        return origin
    return "NOASSERTION"

#: Per-directory patch-group contract. ``classification`` is the upstream
#: posture of the group; ``invariant`` is the architectural invariant that
#: owns it; ``rebase`` is the exact rebase strategy for the next GHC.
PATCH_GROUPS = {
    "adapter": {
        "invariant": "INV-COMP-002",
        "classification": "isolated-version-adapter",
        "rebase": "Re-run the adapter against the next GHC post-unarise dumps; extend the primop allow-list only for classified STG forms, never for unmapped constructs.",
    },
    "identity": {
        "invariant": "INV-COMP-002",
        "classification": "jstg-validator-contract",
        "rebase": "The module.occ identity scheme is frozen; a next-GHC rename is absorbed in the adapter, never in the scheme.",
    },
    "jstg": {
        "invariant": "INV-COMP-002",
        "classification": "jstg-validator-contract",
        "rebase": "The JSTG contract is frozen; the validator is extended only for a new accepted version draft, never to admit drift silently.",
    },
    "sentinel": {
        "invariant": "INV-COMP-001",
        "classification": "isolated-version-adapter",
        "rebase": "Re-observe the pinned frontend build outputs for the next GHC; update expected hashes only from a fresh pinned observation.",
    },
    "corpus": {
        "invariant": "INV-COMP-001",
        "classification": "isolated-version-adapter",
        "rebase": "Pinned corpus dumps are append-only evidence; a next-GHC corpus lands beside them, never over them.",
    },
    "plugin": {
        "invariant": "INV-COMP-001",
        "classification": "isolated-version-adapter",
        "rebase": "Source/typechecker plugins execute at the pinned frontend only; re-pin the plugin interface per GHC release.",
    },
    "series": {
        "invariant": "INV-COMP-001",
        "classification": "isolated-version-adapter",
        "rebase": "Patch series order is preserved; insert next-GHC entries without reordering existing ones.",
    },
}
DEFAULT_PATCH_GROUP = {
    "invariant": "INV-COMP-001",
    "classification": "isolated-version-adapter",
    "rebase": "Top-level rerun driver for the pinned frontend; re-pin per GHC release, never generalize across releases.",
}

#: Haskell imports of GHC modules (L1). This is the detection pattern: it
#: matches every ``import GHC.*`` line, including ``qualified`` and
#: ``{-# SOURCE #-}`` forms that a bare ``^import GHC.`` pattern misses.
#: Whether a match is compiler-internal is decided separately (see
#: ``BOOT_LIBRARY_SURFACE_*``): boot-library surface modules admitted by the
#: boot libraries are the compiled-program surface, not compiler internals.
HS_GHC_INTERNAL_RE = re.compile(
    r"^\s*import\s+(?:qualified\s+)?(?:\{-#\s*SOURCE\s*#-\}\s+)?GHC\.", re.M
)

#: Boot-library surface modules: the compiled-program surface admitted by the
#: boot libraries (base, ghc-prim, ghc-bignum, ghc-internal). An ``import``
#: of one of these inside a backend/RTS/native-hs Haskell file is ordinary
#: Haskell against the boot libraries, not a use of a GHC
#: compiler-implementation module, and does not count as compiler-internal.
BOOT_LIBRARY_SURFACE_MODULES = frozenset(
    {
        "GHC.Base",
        "GHC.Bool",
        "GHC.Char",
        "GHC.Clock",
        "GHC.Conc",
        "GHC.CString",
        "GHC.Enum",
        "GHC.Err",
        "GHC.Exception",
        "GHC.Exts",
        "GHC.Float",
        "GHC.Double",
        "GHC.Int",
        "GHC.IO",
        "GHC.List",
        "GHC.Magic",
        "GHC.Maybe",
        "GHC.Num",
        "GHC.Prim",
        "GHC.Ptr",
        "GHC.Read",
        "GHC.Real",
        "GHC.Show",
        "GHC.Stable",
        "GHC.Stats",
        "GHC.Tuple",
        "GHC.Weak",
        "GHC.Word",
    }
)
BOOT_LIBRARY_SURFACE_PREFIXES = ("GHC.Internal.", "GHC.Foreign.", "GHC.Conc.", "GHC.IO.")


def _ghc_module_of_import(line: str) -> str:
    """The ``GHC.*`` module named by one import line matched by ``HS_GHC_INTERNAL_RE``."""
    m = re.match(
        r"^\s*import\s+(?:qualified\s+)?(?:\{-#\s*SOURCE\s*#-\}\s+)?(GHC\.[A-Za-z0-9_.']*)",
        line,
    )
    return m.group(1) if m else ""


def _is_boot_library_surface(module: str) -> bool:
    return module in BOOT_LIBRARY_SURFACE_MODULES or module.startswith(
        BOOT_LIBRARY_SURFACE_PREFIXES
    )


#: Java imports of GHC packages (no such packages exist in the RTS/compiler;
#: Java test string literals containing Haskell source do not match).
JAVA_GHC_INTERNAL_RE = re.compile(r"^\s*import\s+(?:static\s+)?GHC\.")

HEX64_RE = re.compile(r"^[0-9a-f]{64}$")


class AdapterRefusal(ValueError):
    """Fail-closed refusal of an unmapped next-GHC construct.

    A ``ValueError`` subclass so unmapped primops, unknown node tags, and
    malformed drifted inputs are ordinary value errors to callers while the
    drill can still distinguish adapter refusals from other failures.
    """


# ---------------------------------------------------------------------------
# Live repository readers


def sha256_file(path: Path) -> str:
    return hashlib.sha256(path.read_bytes()).hexdigest()


def sha256_bytes(data: bytes) -> str:
    return hashlib.sha256(data).hexdigest()


def canonical_json_bytes(obj) -> bytes:
    return (json.dumps(obj, indent=2, sort_keys=True) + "\n").encode("utf-8")


def git_ls_files(rel: str) -> list[str]:
    proc = subprocess.run(
        ["git", "ls-files", "--", rel],
        cwd=str(ROOT),
        capture_output=True,
        text=True,
        check=True,
    )
    return sorted(p for p in proc.stdout.splitlines() if p)


# Note [Single-pass tracked-file walks]: directory listings are content
# addressed by the tree, so each distinct directory is walked once per
# process and shared by every caller (component trees, secret scan,
# corpus checks) instead of re-spawning one git walk per caller.
_GIT_LS_CACHE: dict[str, list[str]] = {}


def git_ls_files_cached(rel: str) -> list[str]:
    """Memoized ``git_ls_files``: one walk per directory per process."""
    try:
        return _GIT_LS_CACHE[rel]
    except KeyError:
        pass
    files = git_ls_files(rel)
    _GIT_LS_CACHE[rel] = files
    return files


def read_sources_manifest() -> dict:
    return json.loads((ROOT / "sources" / "manifest.json").read_text(encoding="utf-8"))


def build_pinned_sources() -> dict:
    doc = read_sources_manifest()
    by_id = {s["id"]: s for s in doc["sources"]}
    slim = []
    for s in doc["sources"]:
        slim.append(
            {
                "id": s.get("id"),
                "origin": s.get("origin"),
                "kind": s.get("kind"),
                "ref": s.get("ref"),
                "rev": s.get("rev"),
                "version": s.get("version"),
                "license": s.get("license"),
            }
        )
    return {
        "manifest_path": "sources/manifest.json",
        "manifest_sha256": sha256_file(ROOT / "sources" / "manifest.json"),
        "profile_id": doc.get("profile_id"),
        "sources": slim,
        "bindings": {
            "ghc_src_rev": by_id["ghc-src"].get("rev"),
            "jdk_version": by_id["jdk25"].get("version"),
            "jdk_rev": by_id["jdk25"].get("rev"),
            "nixpkgs_rev": by_id["nixpkgs"].get("rev"),
        },
    }


def build_normative_artifacts() -> list[dict]:
    return [
        {"path": rel, "sha256": sha256_file(ROOT / rel)} for rel in NORMATIVE_ARTIFACTS
    ]


def build_component_tree(rel_dir: str) -> dict:
    files = []
    total_bytes = 0
    for rel in git_ls_files_cached(rel_dir):
        full = ROOT / rel
        digest = sha256_file(full)
        size = full.stat().st_size
        total_bytes += size
        files.append({"path": rel, "sha256": digest, "bytes": size})
    lines = "".join(f"{f['path']}:{f['sha256']}\n" for f in files)
    return {
        "dir": rel_dir,
        "file_count": len(files),
        "total_bytes": total_bytes,
        "tree_sha256": sha256_bytes(lines.encode("utf-8")),
        "files": files,
    }


def component_tree_summary(tree: dict) -> dict:
    """The compact per-component record stored in RELEASE-MANIFEST.json (M5).

    Only counts and the Merkle digest travel in the manifest; the 21,800
    per-file entries stay out of the release document (they are recomputed
    live from the tree by ``--check``).
    """
    return {
        "file_count": tree["file_count"],
        "total_bytes": tree["total_bytes"],
        "tree_sha256": tree["tree_sha256"],
    }


def build_component_trees() -> dict:
    return {d: build_component_tree(d) for d in COMPONENT_DIRS}


def root_tree_digest(trees: dict) -> str:
    lines = "".join(f"{d}:{trees[d]['tree_sha256']}\n" for d in sorted(trees))
    return sha256_bytes(lines.encode("utf-8"))


def archive_payload(trees: dict, artifacts: list[dict]) -> dict:
    return {
        "spec": SPEC_VERSION,
        "component_trees": {
            d: component_tree_summary(trees[d]) for d in sorted(trees)
        },
        "normative_artifacts": artifacts,
    }


def archive_pass_digest() -> str:
    """One independent canonical bundle serialization pass.

    Rebuilds the payload live from the tree, serializes it canonically,
    round-trips it through a fresh temporary directory, and digests the
    normalized archive manifest. Two passes must agree bit-for-bit.
    """
    trees = build_component_trees()
    artifacts = build_normative_artifacts()
    payload = canonical_json_bytes(archive_payload(trees, artifacts))
    with tempfile.TemporaryDirectory(prefix="ghc-jvm-release-pass-") as tmp:
        manifest = Path(tmp) / "archive-manifest.json"
        manifest.write_bytes(payload)
        return sha256_bytes(manifest.read_bytes())


def build_serialization_determinism() -> dict:
    """Manifest serialization determinism (M2): two independent in-process
    canonical serialization passes must agree.

    This verifies deterministic canonical manifest serialization only; a
    detached clean-checkout binary rebuild is tracked separately under
    Goal 0019 (see the scope note and the 0019 completion record).
    """
    pass1 = archive_pass_digest()
    pass2 = archive_pass_digest()
    return {
        "pass1_sha256": pass1,
        "pass2_sha256": pass2,
        "serialization_deterministic": pass1 == pass2,
        "scope_note": (
            "Verifies deterministic in-process canonical manifest "
            "serialization across two independent staging passes; detached "
            "clean-checkout binary rebuild is tracked separately under "
            "Goal 0019."
        ),
    }


def scan_paths_for_secrets(paths: list[str]) -> list[dict]:
    """Match every file against the credential/key patterns (M4).

    Findings record the file and the pattern index/digest only, never the
    matched text, so the manifest cannot itself leak a secret.
    """
    findings: list[dict] = []
    for rel in sorted(set(paths)):
        try:
            data = (ROOT / rel).read_bytes()
        except FileNotFoundError:
            continue
        try:
            text = data.decode("utf-8")
        except UnicodeDecodeError:
            text = data.decode("utf-8", errors="replace")
        # See Note [Single-pass secret scan]: one cheap hint pass skips
        # files that cannot match before running any regex.
        if not any(hint in text for hint in _SECRET_HINTS):
            continue
        for i, rx in enumerate(SECRET_RES):
            if rx.search(text):
                findings.append(
                    {
                        "file": rel,
                        "pattern_index": i,
                        "pattern_digest": _SECRET_PATTERN_DIGESTS[i],
                    }
                )
    return findings


def build_security_scan() -> dict:
    tracked: list[str] = []
    for rel_dir in SECRET_SCAN_DIRS:
        tracked.extend(git_ls_files_cached(rel_dir))
    scanned = sorted(set(tracked))
    existing = [p for p in scanned if (ROOT / p).is_file()]
    findings = scan_paths_for_secrets(existing)
    return {
        # Patterns are stored as digests only, so this very document keeps
        # scanning clean instead of re-introducing the literals it guards.
        "patterns_checked": len(SECRET_RES),
        "pattern_digest": sha256_bytes(
            "\n".join(rx.pattern for rx in SECRET_RES).encode("utf-8")
        ),
        "scanned_directories": list(SECRET_SCAN_DIRS),
        "scanned_files": scanned,
        "scanned_file_count": len(scanned),
        "findings": findings,
        "clean": not findings,
    }


# ---------------------------------------------------------------------------
# Next-GHC version-adapter drill (INV-COMP-002 maintenance model)
#
# The drill executes a concrete two-leg exercise against the real repository
# adapter classifier and JSTG validator code:
#   Leg A: a structured ghc-9.16-preview drifted STG input AST
#          (GHC916_PREVIEW_POSITIVE_INPUT) is translated field-by-field by
#          adapt_ghc916_preview_to_jstg() into a complete JSTG document,
#          which the real JSTG v2 validator (jstg2/validate.py) must accept
#          with 0 errors. A single-field variant input must also validate
#          with 0 errors under a different canonical digest, proving the
#          adapter genuinely translates its input (H1/M1).
#   Leg B: a ghc-9.16-preview dump carrying an unmapped experimental primop
#          is refused fail-closed through the real Goal 0002 text classifier
#          (patches/ghc/adapter/refuse.py: classify_text + forms_in_dump).
# Neither leg touches jvm/compiler/ or jvm/rts/ (backend_rts_files_modified
# is 0 by construction: the drill is in-memory plus docs/release/ output).
# The pinned post-unarise fixture jstg2/fixtures/pos.C5Unar-O0.json was used
# only as a structural reference while writing the translator below; it is
# never read at runtime by adapt_ghc916_preview_to_jstg().

DRILL_GHC_VERSION = "9.16-preview"
DRILL_UNMAPPED_PRIMOP = "GHC916ExperimentalUnmappedOp#"

#: 9.16-renamed primop spellings mapped to their canonical JSTG names.
PRIMOP_MAP_V916 = {
    "IntAdd916#": "+#",
    "IntSub916#": "-#",
    "IntMul916#": "*#",
}

#: 9.16 primitive-representation tags mapped to canonical JSTG reps.
PRIM_REP_MAP_V916 = {
    "IntRep": "int",
    "WordRep": "word",
    "AddrRep": "addr",
    "LiftedRep": "lifted",
    "FloatRep": "float",
    "DoubleRep": "double",
}

#: 9.16 STG node tags the adapter understands. Anything else is refused.
KNOWN_RHS_TAGS_V916 = frozenset({"StgRhsClosureV916"})
KNOWN_BODY_TAGS_V916 = frozenset({"StgOpAppV916", "StgConAppV916"})
KNOWN_ARG_TAGS_V916 = frozenset({"StgLitV916"})

DRILL_JSTG_VERSION = "2.2-draft"
DRILL_OPT_FLAGS = ["Opt_DoEtaReduction"]
DRILL_FRONTEND = "ghc-jvm-frontend 0.1"

#: Structured ghc-9.16-preview drifted STG input AST: 9.16-shaped algebraic
#: datatype declarations plus 9.16-shaped post-unarise top-level bindings
#: using 9.16 node tags and 9.16-renamed primop spellings.
GHC916_PREVIEW_POSITIVE_INPUT: dict = {
    "ghc_version": "9.16-preview",
    "unit_id": "main",
    "module_name": "Drill916",
    "ghc916_alg_types": [
        {
            "type_unit": "ghc-prim",
            "type_module": "GHC.Types",
            "type_name": "Int",
            "constructors": [
                {
                    "con_name": "I#",
                    "con_tag_v916": 1,
                    "arg_prim_reps_v916": ["IntRep"],
                }
            ],
        }
    ],
    "ghc916_top_binds": [
        {
            "bind_name": "drillAdd",
            "rhs_v916": "StgRhsClosureV916",
            "body_v916": {
                "node": "StgOpAppV916",
                "primop_v916": "IntAdd916#",
                "args_v916": [
                    {"node": "StgLitV916", "lit_int": 40},
                    {"node": "StgLitV916", "lit_int": 2},
                ],
            },
        },
        {
            "bind_name": "drillWrap",
            "rhs_v916": "StgRhsClosureV916",
            "body_v916": {
                "node": "StgConAppV916",
                "con_unit": "ghc-prim",
                "con_module": "GHC.Types",
                "con_name": "I#",
                "args_v916": [
                    {"node": "StgLitV916", "lit_int": 42},
                ],
            },
        },
    ],
}

#: Single-field sensitivity variant: the first literal 40 becomes 99. It
#: must validate with 0 errors under a different canonical digest, while
#: ``interface.hash`` stays identical to the base document's.
GHC916_PREVIEW_VARIANT_DESC = "lhs_lit 40 -> 99 in drillAdd"


def drill_variant_input() -> dict:
    variant = copy.deepcopy(GHC916_PREVIEW_POSITIVE_INPUT)
    variant["ghc916_top_binds"][0]["body_v916"]["args_v916"][0]["lit_int"] = 99
    return variant


#: Primop sensitivity variant: IntAdd916# becomes IntMul916#. It must
#: validate with 0 errors under a canonical digest that differs from both
#: the base and the literal-variant digests, while ``interface.hash`` stays
#: identical to the base document's.
GHC916_PREVIEW_OP_VARIANT_DESC = "primop IntAdd916# -> IntMul916# in drillAdd"


def drill_op_variant_input() -> dict:
    variant = copy.deepcopy(GHC916_PREVIEW_POSITIVE_INPUT)
    variant["ghc916_top_binds"][0]["body_v916"]["primop_v916"] = "IntMul916#"
    return variant


#: Negative-leg dump: post-unarise STG text applying an unmapped 9.16
#: experimental primop. The real adapter classifier must refuse it as an
#: unclassified STG form, and the adapter translator must raise ValueError.
GHC916_PREVIEW_NEGATIVE_DUMP = (
    "Drill916\n"
    "  sat_s1 = \\r [x] -> case +# [x 1#] of wild { DEFAULT -> wild };\n"
    f"  bad_s2 = \\r [y] -> case {DRILL_UNMAPPED_PRIMOP} [y] of v {{ DEFAULT -> v }};\n"
)

DRIFT_TABLE = [
    {
        "id": "drift-version-tag",
        "ghc_916_shape": "post-unarise STG input carries version tag 9.16-preview",
        "adapter_action": "validate ghc_version == 9.16-preview and record it in producer.ghc; any other version is refused fail-closed",
    },
    {
        "id": "drift-node-tags",
        "ghc_916_shape": "9.16-specific node tags StgRhsClosureV916, StgOpAppV916, StgConAppV916, StgLitV916",
        "adapter_action": "translate each known tag into its canonical JSTG node; any unknown tag is refused fail-closed",
    },
    {
        "id": "drift-primop-renames",
        "ghc_916_shape": "9.16-renamed primop spellings IntAdd916#, IntSub916#, IntMul916#",
        "adapter_action": "map to canonical +#, -#, *#; any unmapped primop (e.g. GHC916ExperimentalUnmappedOp#) is refused fail-closed",
    },
    {
        "id": "drift-algtype-reps",
        "ghc_916_shape": "9.16 algebraic datatype declarations with con_tag_v916 and arg_prim_reps_v916 (e.g. IntRep)",
        "adapter_action": "translate into canonical constructors/tycons entries; unknown rep tags are refused fail-closed",
    },
    {
        "id": "drift-literals",
        "ghc_916_shape": "integer literal operands carried as StgLitV916 lit_int fields",
        "adapter_action": "translate verbatim into canonical number literals, so the output digest depends on every input literal",
    },
]


def _require_nonempty_str(value, field: str) -> str:
    if not isinstance(value, str) or not value or value.strip() != value:
        raise AdapterRefusal(
            f"REFUSE ghc_version={DRILL_GHC_VERSION} form=input:{field} "
            f"reason=malformed-9.16-input (expected a non-empty string)"
        )
    if any(ch.isspace() or ch == "/" for ch in value):
        raise AdapterRefusal(
            f"REFUSE ghc_version={DRILL_GHC_VERSION} form=input:{field} "
            f"reason=malformed-9.16-input (must not contain whitespace or '/')"
        )
    return value


def _require_lit_int(value, where: str) -> int:
    if not isinstance(value, int) or isinstance(value, bool):
        raise AdapterRefusal(
            f"REFUSE ghc_version={DRILL_GHC_VERSION} form=input:{where} "
            f"reason=malformed-9.16-input (expected an integer literal)"
        )
    if not 0 <= value < jstg_canonical.LIMIT:
        raise AdapterRefusal(
            f"REFUSE ghc_version={DRILL_GHC_VERSION} form=input:{where} "
            f"reason=malformed-9.16-input (literal out of canonical range)"
        )
    return value


def _interface_header(stg_input: dict) -> dict:
    """Module interface header for ``interface.hash`` (MEDIUM-1).

    Covers the interface identity only: ``ghc_version``, ``unit_id``,
    ``module_name``, the declared ``ghc916_alg_types``, and the top-level
    binder names/arities. Expression-body literals (``lit_int``) and primop
    spellings (``primop_v916`` / constructor operands) are excluded, so a
    literal variant (``40`` -> ``99``) or primop variant (``IntAdd916#`` ->
    ``IntMul916#``) inside a binding RHS leaves ``interface.hash``
    unchanged.
    """
    binders: list[dict] = []
    top_binds = stg_input.get("ghc916_top_binds")
    if isinstance(top_binds, list):
        for bind in top_binds:
            if not isinstance(bind, dict):
                continue
            body = bind.get("body_v916")
            args = body.get("args_v916") if isinstance(body, dict) else None
            binders.append(
                {
                    "arg_count": len(args) if isinstance(args, list) else 0,
                    "bind_name": bind.get("bind_name"),
                }
            )
    return {
        "binders": binders,
        "ghc916_alg_types": stg_input.get("ghc916_alg_types"),
        "ghc_version": stg_input.get("ghc_version"),
        "module_name": stg_input.get("module_name"),
        "unit_id": stg_input.get("unit_id"),
    }


def _drill_add_op_and_lits(doc: dict) -> tuple[object, list[int]]:
    """Translated ``drillAdd`` binding RHS summary (MEDIUM-1 AST assertion).

    Returns ``(primop_name, integer_literals)`` for the ``drillAdd`` op
    binding, e.g. ``("+#", [40, 2])``. Raises ``AdapterRefusal`` when the
    translated ``binds`` AST carries no such op binding.
    """
    for group in doc.get("bindings", []):
        if not isinstance(group, dict):
            continue
        for entry in group.get("binds", []):
            if not isinstance(entry, dict):
                continue
            binder = entry.get("binder", {})
            binder_id = binder.get("id", {}) if isinstance(binder, dict) else {}
            if binder_id.get("name") != "drillAdd":
                continue
            rhs = entry.get("rhs", {})
            body = rhs.get("body", {}) if isinstance(rhs, dict) else {}
            if not isinstance(body, dict) or body.get("e") != "op":
                raise AdapterRefusal(
                    "REFUSE reason=malformed-drill-binds (drillAdd is not an op site)"
                )
            op = body.get("op", {})
            op_name = op.get("name") if isinstance(op, dict) else None
            lits: list[int] = []
            for arg in body.get("args", []):
                if not isinstance(arg, dict):
                    raise AdapterRefusal(
                        "REFUSE reason=malformed-drill-binds (drillAdd operand is not a literal)"
                    )
                lit = arg.get("lit", {})
                try:
                    lits.append(int(lit.get("value")))
                except (TypeError, ValueError):
                    raise AdapterRefusal(
                        "REFUSE reason=malformed-drill-binds (drillAdd operand is not an integer literal)"
                    )
            return op_name, lits
    raise AdapterRefusal(
        "REFUSE reason=malformed-drill-binds (no drillAdd binding in translated JSTG)"
    )


def adapt_ghc916_preview_to_jstg(stg_input: dict) -> dict:
    """Translate one structured ghc-9.16-preview STG input into a JSTG document.

    Every field of ``stg_input`` is validated and translated: ``unit_id`` /
    ``module_name`` become the JSTG module identity, ``ghc916_alg_types``
    become the constructors/tycons tables, and ``ghc916_top_binds`` (binder
    names, mapped primops, integer literals) become the bindings. Unknown
    node tags, unmapped primops, unknown rep tags, or malformed fields raise
    ``AdapterRefusal`` (a ``ValueError``). Nothing is copied from a pinned
    fixture: the document is constructed directly from ``stg_input``.
    """
    if not isinstance(stg_input, dict):
        raise AdapterRefusal(
            "REFUSE form=input reason=malformed-9.16-input (expected a dict)"
        )
    ghc_version = stg_input.get("ghc_version")
    if ghc_version != DRILL_GHC_VERSION:
        raise AdapterRefusal(
            f"REFUSE ghc_version={ghc_version!r} form=input:ghc_version "
            f"reason=unmapped-9.16-construct (this adapter handles exactly "
            f"{DRILL_GHC_VERSION!r})"
        )
    for field in ("unit_id", "module_name"):
        if field not in stg_input:
            raise AdapterRefusal(
                f"REFUSE ghc_version={ghc_version} form=input:{field} "
                f"reason=malformed-9.16-input (missing field)"
            )
    unit_id = _require_nonempty_str(stg_input["unit_id"], "unit_id")
    module_name = _require_nonempty_str(stg_input["module_name"], "module_name")
    for field in ("ghc916_alg_types", "ghc916_top_binds"):
        if field not in stg_input:
            raise AdapterRefusal(
                f"REFUSE ghc_version={ghc_version} form=input:{field} "
                f"reason=malformed-9.16-input (missing field)"
            )
    alg_types = stg_input["ghc916_alg_types"]
    top_binds = stg_input["ghc916_top_binds"]
    if not isinstance(alg_types, list) or not alg_types:
        raise AdapterRefusal(
            f"REFUSE ghc_version={ghc_version} form=input:ghc916_alg_types "
            f"reason=malformed-9.16-input (expected a non-empty list)"
        )
    if not isinstance(top_binds, list) or not top_binds:
        raise AdapterRefusal(
            f"REFUSE ghc_version={ghc_version} form=input:ghc916_top_binds "
            f"reason=malformed-9.16-input (expected a non-empty list)"
        )

    # Declared constructors: (unit, module, name) -> canonical JSTG identities.
    declared: dict[tuple[str, str, str], dict] = {}
    constructors: list[dict] = []
    tycons: list[dict] = []
    for tycon in alg_types:
        if not isinstance(tycon, dict):
            raise AdapterRefusal(
                f"REFUSE ghc_version={ghc_version} form=input:alg-type "
                f"reason=malformed-9.16-input (expected a dict)"
            )
        for field in ("type_unit", "type_module", "type_name"):
            if field not in tycon:
                raise AdapterRefusal(
                    f"REFUSE ghc_version={ghc_version} form=input:{field} "
                    f"reason=malformed-9.16-input (missing field)"
                )
        type_unit = _require_nonempty_str(tycon["type_unit"], "type_unit")
        type_module = _require_nonempty_str(tycon["type_module"], "type_module")
        type_name = _require_nonempty_str(tycon["type_name"], "type_name")
        con_decls = tycon.get("constructors")
        if not isinstance(con_decls, list) or not con_decls:
            raise AdapterRefusal(
                f"REFUSE ghc_version={ghc_version} form=input:constructors "
                f"reason=malformed-9.16-input (expected a non-empty list)"
            )
        tycon_id = {
            "entity": "tycon",
            "module": type_module,
            "name": type_name,
            "ns": "t",
            "unit": type_unit,
        }
        tycon_cons: list[dict] = []
        for order, con in enumerate(con_decls, start=1):
            if not isinstance(con, dict):
                raise AdapterRefusal(
                    f"REFUSE ghc_version={ghc_version} form=input:constructor "
                    f"reason=malformed-9.16-input (expected a dict)"
                )
            for field in ("con_name", "con_tag_v916", "arg_prim_reps_v916"):
                if field not in con:
                    raise AdapterRefusal(
                        f"REFUSE ghc_version={ghc_version} form=input:{field} "
                        f"reason=malformed-9.16-input (missing field)"
                    )
            con_name = _require_nonempty_str(con["con_name"], "con_name")
            tag = con["con_tag_v916"]
            if not isinstance(tag, int) or isinstance(tag, bool) or tag != order:
                raise AdapterRefusal(
                    f"REFUSE ghc_version={ghc_version} form=constructor:{con_name} "
                    f"reason=malformed-9.16-input (con_tag_v916 must run 1..n "
                    f"in declaration order)"
                )
            rep_tags = con["arg_prim_reps_v916"]
            if not isinstance(rep_tags, list):
                raise AdapterRefusal(
                    f"REFUSE ghc_version={ghc_version} form=constructor:{con_name} "
                    f"reason=malformed-9.16-input (arg_prim_reps_v916 must be "
                    f"a list)"
                )
            field_reps = []
            for rep_tag in rep_tags:
                if rep_tag not in PRIM_REP_MAP_V916:
                    raise AdapterRefusal(
                        f"REFUSE ghc_version={ghc_version} form=rep:{rep_tag} "
                        f"reason=unmapped-9.16-construct (no adapter mapping "
                        f"into the pinned JSTG contract)"
                    )
                field_reps.append(PRIM_REP_MAP_V916[rep_tag])
            con_id = {
                "entity": "constructor",
                "module": type_module,
                "name": con_name,
                "ns": "d",
                "unit": type_unit,
            }
            key = (type_unit, type_module, con_name)
            if key in declared:
                raise AdapterRefusal(
                    f"REFUSE ghc_version={ghc_version} form=constructor:{con_name} "
                    f"reason=malformed-9.16-input (declared twice)"
                )
            declared[key] = {"id": con_id, "tycon": tycon_id, "arity": len(field_reps)}
            constructors.append(
                {
                    "field_reps": field_reps,
                    "id": con_id,
                    "rep_arity": len(field_reps),
                    "tag": tag,
                    "tycon": tycon_id,
                }
            )
            tycon_cons.append({"id": con_id, "tag": tag})
        tycons.append({"constructors": tycon_cons, "id": tycon_id})

    def _translate_lit(arg: dict, where: str) -> dict:
        if not isinstance(arg, dict) or arg.get("node") not in KNOWN_ARG_TAGS_V916:
            raise AdapterRefusal(
                f"REFUSE ghc_version={ghc_version} form=arg:{arg!r} "
                f"reason=unmapped-9.16-construct (expected one of "
                f"{sorted(KNOWN_ARG_TAGS_V916)})"
            )
        if "lit_int" not in arg:
            raise AdapterRefusal(
                f"REFUSE ghc_version={ghc_version} form=input:{where} "
                f"reason=malformed-9.16-input (StgLitV916 needs lit_int)"
            )
        value = _require_lit_int(arg["lit_int"], where)
        return {"lit": {"l": "number", "type": "int", "value": str(value)}}

    seen_binders: set[str] = set()
    binds: list[dict] = []
    for bind in top_binds:
        if not isinstance(bind, dict):
            raise AdapterRefusal(
                f"REFUSE ghc_version={ghc_version} form=input:bind "
                f"reason=malformed-9.16-input (expected a dict)"
            )
        for field in ("bind_name", "rhs_v916", "body_v916"):
            if field not in bind:
                raise AdapterRefusal(
                    f"REFUSE ghc_version={ghc_version} form=input:{field} "
                    f"reason=malformed-9.16-input (missing field)"
                )
        bind_name = _require_nonempty_str(bind["bind_name"], "bind_name")
        if bind_name in seen_binders:
            raise AdapterRefusal(
                f"REFUSE ghc_version={ghc_version} form=binder:{bind_name} "
                f"reason=malformed-9.16-input (binder bound twice)"
            )
        seen_binders.add(bind_name)
        if bind["rhs_v916"] not in KNOWN_RHS_TAGS_V916:
            raise AdapterRefusal(
                f"REFUSE ghc_version={ghc_version} form=rhs:{bind['rhs_v916']} "
                f"reason=unmapped-9.16-construct (no adapter mapping into "
                f"the pinned JSTG contract)"
            )
        body = bind["body_v916"]
        if not isinstance(body, dict) or body.get("node") not in KNOWN_BODY_TAGS_V916:
            raise AdapterRefusal(
                f"REFUSE ghc_version={ghc_version} form=body:{body!r} "
                f"reason=unmapped-9.16-construct (expected one of "
                f"{sorted(KNOWN_BODY_TAGS_V916)})"
            )
        binder_id = {
            "entity": "binding",
            "module": module_name,
            "name": bind_name,
            "ns": "v",
            "unit": unit_id,
        }
        if body["node"] == "StgOpAppV916":
            primop = body.get("primop_v916")
            if primop not in PRIMOP_MAP_V916:
                raise AdapterRefusal(
                    f"REFUSE ghc_version={ghc_version} form={primop} "
                    f"reason=unmapped-9.16-construct (no adapter mapping "
                    f"into the pinned JSTG contract)"
                )
            args = body.get("args_v916")
            if not isinstance(args, list) or len(args) != 2:
                raise AdapterRefusal(
                    f"REFUSE ghc_version={ghc_version} form=input:args_v916 "
                    f"reason=malformed-9.16-input (an op site needs exactly "
                    f"two StgLitV916 operands)"
                )
            rhs_body = {
                "args": [
                    _translate_lit(args[0], f"{bind_name}/lhs"),
                    _translate_lit(args[1], f"{bind_name}/rhs"),
                ],
                "e": "op",
                "op": {"k": "primop", "name": PRIMOP_MAP_V916[primop]},
                "result_reps": ["int"],
            }
            rhs = {
                "args": [],
                "body": rhs_body,
                "ccs": "dont-care",
                "free": [],
                "kind": "closure",
                "type_reps": ["int"],
                "update": "reentrant",
            }
            binder = {"exported": True, "id": binder_id, "reps": ["int"]}
        else:  # StgConAppV916
            for field in ("con_unit", "con_module", "con_name"):
                if field not in body:
                    raise AdapterRefusal(
                        f"REFUSE ghc_version={ghc_version} form=input:{field} "
                        f"reason=malformed-9.16-input (missing field)"
                    )
            con_unit = _require_nonempty_str(body["con_unit"], "con_unit")
            con_module = _require_nonempty_str(body["con_module"], "con_module")
            con_name = _require_nonempty_str(body["con_name"], "con_name")
            entry = declared.get((con_unit, con_module, con_name))
            if entry is None:
                raise AdapterRefusal(
                    f"REFUSE ghc_version={ghc_version} form=constructor:{con_name} "
                    f"reason=unmapped-9.16-construct (not declared in "
                    f"ghc916_alg_types)"
                )
            args = body.get("args_v916")
            if not isinstance(args, list) or len(args) != entry["arity"]:
                raise AdapterRefusal(
                    f"REFUSE ghc_version={ghc_version} form=constructor:{con_name} "
                    f"reason=malformed-9.16-input (needs exactly "
                    f"{entry['arity']} StgLitV916 operands)"
                )
            rhs_body = {
                "arg_reps": [],
                "args": [
                    _translate_lit(a, f"{bind_name}/con-arg{k}")
                    for k, a in enumerate(args)
                ],
                "con": entry["id"],
                "e": "con",
            }
            rhs = {
                "args": [],
                "body": rhs_body,
                "ccs": "dont-care",
                "free": [],
                "kind": "closure",
                "type_reps": ["lifted"],
                "update": "reentrant",
            }
            binder = {"exported": True, "id": binder_id, "reps": ["lifted"]}
        binds.append(
            {"binds": [{"binder": binder, "rhs": rhs}], "kind": "bind", "rec": False}
        )

    # MEDIUM-1: the module interface hash covers the interface header only
    # (version/unit/module identities, declared algebraic types, and
    # top-level binder names/arities) so editing an expression-body literal
    # (40 -> 99) or primop (IntAdd916# -> IntMul916#) inside a binding RHS
    # leaves interface.hash unchanged.
    interface_hash = sha256_bytes(
        canonical_json_bytes(_interface_header(stg_input))
    )[:32]
    return {
        "bindings": binds,
        "constructors": constructors,
        "externals": [],
        "format": "jstg",
        "interface": {"hash": interface_hash, "imports": []},
        "module": {"name": module_name, "unit": unit_id},
        "opt": "-O0",
        "opt_flags": list(DRILL_OPT_FLAGS),
        "producer": {"frontend": DRILL_FRONTEND, "ghc": ghc_version},
        "profile": {
            "jstg_abi": "jstg-" + DRILL_JSTG_VERSION,
            "machine_model": "jvm64",
            "profile_id": "stable-ghc-9.14",
            "source_profile": "stable-ghc-9.14",
            "word_bits": 64,
        },
        "requires": [],
        "tycons": tycons,
        "version": DRILL_JSTG_VERSION,
    }


def _canonical_doc_bytes(doc: dict) -> bytes:
    """Canonical JSTG bytes for one adapted document."""
    return jstg_canonical.render(doc)


def classify_negative_dump(dump_text: str) -> dict:
    """Classify one 9.16-preview dump through the real adapter classifier.

    Calls the repository's real ``refuse.classify_text`` (module,
    dump text, source path) plus ``refuse.forms_in_dump``, and reports the
    refusal as a small classification record.
    """
    verdict, diagnostic = adapter_refuse.classify_text(
        "Drill916", dump_text, Path("Drill916.hs")
    )
    forms = adapter_refuse.forms_in_dump(dump_text)
    unclassified = [
        f
        for f in forms
        if f not in adapter_refuse.ALLOW_FORMS and f not in adapter_refuse.DENY_FORMS
    ]
    reason_match = re.search(r"reason=([A-Za-z-]+)", diagnostic)
    reason = reason_match.group(1) if reason_match else ""
    return {
        "verdict": verdict.lower(),
        "status": verdict,
        "reason": reason,
        "forms": forms,
        "unclassified_forms": unclassified,
        "diagnostic": diagnostic,
    }


def run_adapter_drill() -> dict:
    # Leg A: positive drift adaptation through the real v2 validator.
    doc_a = adapt_ghc916_preview_to_jstg(GHC916_PREVIEW_POSITIVE_INPUT)
    run1 = _canonical_doc_bytes(doc_a)
    run2 = _canonical_doc_bytes(
        adapt_ghc916_preview_to_jstg(copy.deepcopy(GHC916_PREVIEW_POSITIVE_INPUT))
    )
    byte_identical = run1 == run2
    canonical_sha = sha256_bytes(run1)
    findings = jstg_validate.validate(run1)
    errors = [f"{f.rule} {f.pointer} {f.message}" for f in findings]
    # Input-sensitivity proof: the single-field literal variant and the
    # primop variant must each validate with 0 errors under a canonical
    # digest that differs from the base, while interface.hash stays
    # identical. The translated binds AST is inspected directly (MEDIUM-1).
    base_op, base_lits = _drill_add_op_and_lits(doc_a)
    base_interface_hash = doc_a["interface"]["hash"]
    base_ast_ok = base_op == "+#" and base_lits == [40, 2]
    variant_input = drill_variant_input()
    variant_doc = adapt_ghc916_preview_to_jstg(variant_input)
    variant_bytes = _canonical_doc_bytes(variant_doc)
    variant_sha = sha256_bytes(variant_bytes)
    variant_findings = jstg_validate.validate(variant_bytes)
    variant_errors = [
        f"{f.rule} {f.pointer} {f.message}" for f in variant_findings
    ]
    variant_op, variant_lits = _drill_add_op_and_lits(variant_doc)
    variant_interface_hash = variant_doc["interface"]["hash"]
    variant_ast_ok = (
        variant_op == "+#"
        and variant_lits == [99, 2]
        and 40 not in variant_lits
        and variant_interface_hash == base_interface_hash
    )
    op_variant_input = drill_op_variant_input()
    op_variant_doc = adapt_ghc916_preview_to_jstg(op_variant_input)
    op_variant_bytes = _canonical_doc_bytes(op_variant_doc)
    op_variant_sha = sha256_bytes(op_variant_bytes)
    op_variant_findings = jstg_validate.validate(op_variant_bytes)
    op_variant_errors = [
        f"{f.rule} {f.pointer} {f.message}" for f in op_variant_findings
    ]
    op_variant_op, op_variant_lits = _drill_add_op_and_lits(op_variant_doc)
    op_variant_interface_hash = op_variant_doc["interface"]["hash"]
    op_variant_ast_ok = (
        op_variant_op == "*#"
        and op_variant_op != "+#"
        and op_variant_interface_hash == base_interface_hash
    )
    op_variant_digests_differ = (
        op_variant_sha != canonical_sha and op_variant_sha != variant_sha
    )
    positive_leg = {
        "ghc_version": DRILL_GHC_VERSION,
        "positive_input": copy.deepcopy(GHC916_PREVIEW_POSITIVE_INPUT),
        "canonical_sha256": canonical_sha,
        "canonical_jstg_sha256": canonical_sha,
        "canonical_bytes": len(run1),
        "runs_byte_identical": byte_identical,
        "validation_error_count": len(findings),
        "validation_errors": errors,
        "base_drillAdd_op": base_op,
        "base_drillAdd_lits": base_lits,
        "base_interface_hash": base_interface_hash,
        "base_translated_ast_ok": base_ast_ok,
        "variant_description": GHC916_PREVIEW_VARIANT_DESC,
        "variant_sensitivity_sha256": variant_sha,
        "variant_validation_error_count": len(variant_findings),
        "variant_validation_errors": variant_errors,
        "variant_interface_hash": variant_interface_hash,
        "variant_drillAdd_op": variant_op,
        "variant_drillAdd_lits": variant_lits,
        "variant_interface_hash_matches_base": variant_interface_hash
        == base_interface_hash,
        "variant_translated_ast_ok": variant_ast_ok,
        "sensitivity_digests_differ": variant_sha != canonical_sha,
        "op_variant_description": GHC916_PREVIEW_OP_VARIANT_DESC,
        "op_variant_sensitivity_sha256": op_variant_sha,
        "op_variant_validation_error_count": len(op_variant_findings),
        "op_variant_validation_errors": op_variant_errors,
        "op_variant_interface_hash": op_variant_interface_hash,
        "op_variant_drillAdd_op": op_variant_op,
        "op_variant_drillAdd_lits": op_variant_lits,
        "op_variant_interface_hash_matches_base": op_variant_interface_hash
        == base_interface_hash,
        "op_variant_translated_ast_ok": op_variant_ast_ok,
        "op_variant_sensitivity_digests_differ": op_variant_digests_differ,
        "backend_rts_files_modified": 0,
        "valid": (not findings)
        and (not variant_findings)
        and (not op_variant_findings)
        and (variant_sha != canonical_sha)
        and op_variant_digests_differ
        and base_ast_ok
        and variant_ast_ok
        and op_variant_ast_ok
        and byte_identical,
    }
    # Leg B: negative refusal through the real Goal 0002 text classifier.
    classification = classify_negative_dump(GHC916_PREVIEW_NEGATIVE_DUMP)
    refused = (
        classification["verdict"] == "refuse"
        and classification["reason"] == "unclassified-stg-form"
        and DRILL_UNMAPPED_PRIMOP in classification["unclassified_forms"]
    )
    adapter_value_error = False
    try:
        bad = copy.deepcopy(GHC916_PREVIEW_POSITIVE_INPUT)
        bad["ghc916_top_binds"][0]["body_v916"]["primop_v916"] = DRILL_UNMAPPED_PRIMOP
        adapt_ghc916_preview_to_jstg(bad)
    except ValueError:
        adapter_value_error = True
    negative_leg = {
        "ghc_version": DRILL_GHC_VERSION,
        "input_primop": DRILL_UNMAPPED_PRIMOP,
        "negative_dump_sha256": sha256_bytes(
            GHC916_PREVIEW_NEGATIVE_DUMP.encode("utf-8")
        ),
        "forms_extracted_by_adapter_classifier": classification["forms"],
        "unmapped_form_visible_to_classifier": DRILL_UNMAPPED_PRIMOP
        in classification["forms"],
        "classification": {
            "verdict": classification["verdict"],
            "reason": classification["reason"],
            "unclassified_forms": classification["unclassified_forms"],
        },
        "refused": refused and adapter_value_error,
        "adapter_value_error_on_unmapped_primop": adapter_value_error,
        "diagnostic": classification["diagnostic"],
    }
    return {
        "adapter_function": "adapt_ghc916_preview_to_jstg",
        "adapter_code": "scripts/build_release_manifest.py",
        "validator_code": "jstg2/validate.py",
        "classifier_code": "patches/ghc/adapter/refuse.py:classify_text+forms_in_dump",
        "drift_table": DRIFT_TABLE,
        "primop_map_v916": PRIMOP_MAP_V916,
        "positive_leg": positive_leg,
        "negative_leg": negative_leg,
    }


def validate_adapter_drill(drill: dict) -> list[str]:
    problems: list[str] = []
    pos = drill.get("positive_leg", {})
    neg = drill.get("negative_leg", {})
    if pos.get("valid") is not True:
        problems.append("adapter drill positive leg is not valid")
    if pos.get("validation_error_count") not in (0,):
        problems.append(
            f"adapter drill positive leg has {pos.get('validation_error_count')} validation errors"
        )
    if pos.get("variant_validation_error_count") not in (0,):
        problems.append(
            "adapter drill sensitivity variant has "
            f"{pos.get('variant_validation_error_count')} validation errors"
        )
    if pos.get("sensitivity_digests_differ") is not True:
        problems.append("adapter drill sensitivity digests do not differ")
    if pos.get("op_variant_validation_error_count") not in (0,):
        problems.append(
            "adapter drill primop variant has "
            f"{pos.get('op_variant_validation_error_count')} validation errors"
        )
    if pos.get("op_variant_sensitivity_digests_differ") is not True:
        problems.append("adapter drill primop variant digests do not differ")
    if pos.get("base_translated_ast_ok") is not True:
        problems.append("adapter drill base translated binds AST mismatch")
    if pos.get("variant_translated_ast_ok") is not True:
        problems.append("adapter drill literal-variant translated binds AST mismatch")
    if pos.get("op_variant_translated_ast_ok") is not True:
        problems.append("adapter drill primop-variant translated binds AST mismatch")
    if pos.get("variant_interface_hash_matches_base") is not True:
        problems.append("adapter drill literal-variant interface.hash drifted")
    if pos.get("op_variant_interface_hash_matches_base") is not True:
        problems.append("adapter drill primop-variant interface.hash drifted")
    if not pos.get("runs_byte_identical"):
        problems.append("adapter drill runs are not byte-identical")
    if pos.get("backend_rts_files_modified") != 0:
        problems.append("adapter drill modified backend/RTS files")
    if neg.get("refused") is not True:
        problems.append("adapter drill negative leg did not refuse")
    if not neg.get("diagnostic"):
        problems.append("adapter drill negative leg has no refusal diagnostic")
    if neg.get("adapter_value_error_on_unmapped_primop") is not True:
        problems.append(
            "adapter drill negative leg did not demonstrate the ValueError refusal"
        )
    # Fail closed against stale recorded fields: re-run everything live.
    try:
        live_doc = adapt_ghc916_preview_to_jstg(GHC916_PREVIEW_POSITIVE_INPUT)
        live_sha = sha256_bytes(_canonical_doc_bytes(live_doc))
        if live_sha != pos.get("canonical_sha256"):
            problems.append(
                "adapter drill canonical JSTG digest does not match live adaptation"
            )
        if live_sha != pos.get("canonical_jstg_sha256"):
            problems.append(
                "adapter drill canonical_jstg_sha256 does not match live adaptation"
            )
        live_findings = jstg_validate.validate(_canonical_doc_bytes(live_doc))
        if live_findings:
            problems.append("live re-adaptation fails real JSTG validation")
        if pos.get("positive_input") != GHC916_PREVIEW_POSITIVE_INPUT:
            problems.append("recorded positive input drifted from the live drill input")
        live_variant = adapt_ghc916_preview_to_jstg(drill_variant_input())
        live_variant_sha = sha256_bytes(_canonical_doc_bytes(live_variant))
        if live_variant_sha != pos.get("variant_sensitivity_sha256"):
            problems.append(
                "adapter drill variant digest does not match live re-adaptation"
            )
        if live_variant_sha == live_sha:
            problems.append("live sensitivity variant digest does not differ")
        if jstg_validate.validate(_canonical_doc_bytes(live_variant)):
            problems.append("live sensitivity variant fails real JSTG validation")
        # MEDIUM-1 live translated-AST assertions: interface.hash must be
        # identical across base/literal/primop variants while the binds AST
        # carries the expected primop and literals.
        live_base_op, live_base_lits = _drill_add_op_and_lits(live_doc)
        if live_base_op != "+#" or live_base_lits != [40, 2]:
            problems.append("live base translated binds AST mismatch")
        if live_doc["interface"]["hash"] != pos.get("base_interface_hash"):
            problems.append("live base interface.hash does not match the record")
        live_variant_op, live_variant_lits = _drill_add_op_and_lits(live_variant)
        if live_variant_op != "+#" or live_variant_lits != [99, 2]:
            problems.append("live literal-variant translated binds AST mismatch")
        if 40 in live_variant_lits:
            problems.append("live literal-variant still carries literal 40")
        if live_variant["interface"]["hash"] != live_doc["interface"]["hash"]:
            problems.append("live literal-variant interface.hash drifted")
        if live_variant["interface"]["hash"] != pos.get("variant_interface_hash"):
            problems.append("live literal-variant interface.hash does not match the record")
        live_op_variant = adapt_ghc916_preview_to_jstg(drill_op_variant_input())
        live_op_variant_sha = sha256_bytes(_canonical_doc_bytes(live_op_variant))
        if live_op_variant_sha != pos.get("op_variant_sensitivity_sha256"):
            problems.append(
                "adapter drill primop variant digest does not match live re-adaptation"
            )
        if live_op_variant_sha == live_sha or live_op_variant_sha == live_variant_sha:
            problems.append("live primop variant digest does not differ from both")
        if jstg_validate.validate(_canonical_doc_bytes(live_op_variant)):
            problems.append("live primop variant fails real JSTG validation")
        live_op_op, live_op_lits = _drill_add_op_and_lits(live_op_variant)
        if live_op_op != "*#":
            problems.append("live primop-variant translated binds AST mismatch")
        if live_op_variant["interface"]["hash"] != live_doc["interface"]["hash"]:
            problems.append("live primop-variant interface.hash drifted")
        if live_op_variant["interface"]["hash"] != pos.get("op_variant_interface_hash"):
            problems.append("live primop-variant interface.hash does not match the record")
    except AdapterRefusal as exc:
        problems.append(f"live re-adaptation refused the positive leg: {exc}")
    try:
        live_classification = classify_negative_dump(GHC916_PREVIEW_NEGATIVE_DUMP)
        recorded = neg.get("classification", {})
        if live_classification["verdict"] != recorded.get("verdict"):
            problems.append("live classification verdict does not match the record")
        if live_classification["reason"] != recorded.get("reason"):
            problems.append("live classification reason does not match the record")
        if (
            live_classification["unclassified_forms"]
            != recorded.get("unclassified_forms")
        ):
            problems.append(
                "live classification unclassified forms do not match the record"
            )
        if live_classification["verdict"] != "refuse":
            problems.append("live classification does not refuse")
        if live_classification["reason"] != "unclassified-stg-form":
            problems.append("live classification reason is not unclassified-stg-form")
        if DRILL_UNMAPPED_PRIMOP not in live_classification["unclassified_forms"]:
            problems.append("live classification misses the unmapped primop")
        if (
            sha256_bytes(GHC916_PREVIEW_NEGATIVE_DUMP.encode("utf-8"))
            != neg.get("negative_dump_sha256")
        ):
            problems.append("recorded negative dump digest drifted")
        bad = copy.deepcopy(GHC916_PREVIEW_POSITIVE_INPUT)
        bad["ghc916_top_binds"][0]["body_v916"]["primop_v916"] = DRILL_UNMAPPED_PRIMOP
        try:
            adapt_ghc916_preview_to_jstg(bad)
            problems.append("live adapter accepted the unmapped primop")
        except ValueError:
            pass
    except AdapterRefusal as exc:
        problems.append(f"live negative-leg classification failed: {exc}")
    return problems


# ---------------------------------------------------------------------------
# Manifest and SBOM assembly


def sri_to_hex_digest(nar_hash: str) -> str:
    """Decode a ``sha256-...`` SRI digest into its 64-char hex SHA-256."""
    if not nar_hash.startswith("sha256-"):
        raise ValueError(f"not a sha256 SRI digest: {nar_hash!r}")
    raw = base64.b64decode(nar_hash[len("sha256-"):])
    if len(raw) != 32:
        raise ValueError(f"sha256 SRI digest is not 32 bytes: {nar_hash!r}")
    return raw.hex()


def real_source_digest(source: dict) -> str:
    """The real 64-hex SHA-256 for one ``sources/manifest.json`` entry.

    Prefers the entry's own ``sha256`` hex field; otherwise decodes its
    ``nar_hash`` SRI value. Raises ``ValueError`` when the entry carries
    neither, so no checksum is ever invented.
    """
    direct = source.get("sha256")
    if isinstance(direct, str) and direct:
        if not HEX64_RE.match(direct):
            raise ValueError(
                f"source {source.get('id')} has a malformed sha256 field"
            )
        return direct
    nar_hash = source.get("nar_hash")
    if isinstance(nar_hash, str) and nar_hash:
        return sri_to_hex_digest(nar_hash)
    raise ValueError(f"source {source.get('id')} carries no sha256 or nar_hash")


def read_bcprov_pin() -> dict:
    """Parse the real Bouncy Castle Maven URL and jar SHA-256 from ``nix/bcprov-1.83.nix``."""
    text = (ROOT / "nix" / "bcprov-1.83.nix").read_text(encoding="utf-8")
    urls = re.findall(
        r'"(https://[^"]+/bcprov-jdk18on-1\.83\.jar)"', text
    )
    hex_match = re.search(r"SHA256 \(hex\): ([0-9a-f]{64})", text)
    if not urls or hex_match is None:
        raise ValueError("nix/bcprov-1.83.nix carries no Maven URL or hex SHA-256")
    return {"urls": urls, "sha256_hex": hex_match.group(1), "version": "1.83"}


def build_manifest() -> dict:
    pinned = build_pinned_sources()
    artifacts = build_normative_artifacts()
    trees = build_component_trees()
    return {
        "spec": SPEC_VERSION,
        "generator": "scripts/build_release_manifest.py (machine-generated from live tracked repository file contents; no wall-clock timestamps)",
        "release_profile": RELEASE_PROFILE,
        "pinned_sources": pinned,
        "normative_artifacts": artifacts,
        "component_trees": {
            d: component_tree_summary(trees[d]) for d in sorted(trees)
        },
        "root_tree_sha256": root_tree_digest(trees),
        "manifest_serialization_determinism": build_serialization_determinism(),
        "security_and_credential_scan": build_security_scan(),
        "next_ghc_adapter_drill": run_adapter_drill(),
    }


def build_sbom(manifest: dict) -> dict:
    by_id = {s["id"]: s for s in read_sources_manifest()["sources"]}
    root_sha = manifest["root_tree_sha256"]
    bcprov = read_bcprov_pin()

    def upstream_package(source_id: str) -> dict:
        source = by_id[source_id]
        # MEDIUM-2: nixpkgs-attribute / standard-tag packages carry no
        # standalone content hash (their nar_hash is the enclosing nixpkgs
        # tree hash), so they omit checksums and state provenance in
        # sourceInfo instead of duplicating nixpkgs's hash.
        nixpkgs_rev = by_id["nixpkgs"].get("rev")
        nixpkgs_nar = by_id["nixpkgs"].get("nar_hash")
        if source_id in SBOM_NIXPKGS_ATTR_SOURCE_IDS:
            if source_id == "bootstrap-ghc":
                source_info = (
                    "Pinned via nixpkgs attribute "
                    "nixpkgs#haskell.compiler.ghc984 at nixpkgs rev "
                    f"{nixpkgs_rev} (enclosing nixpkgs flake nar_hash "
                    f"{nixpkgs_nar})."
                )
            elif source_id == "jdk25":
                source_info = (
                    "Pinned via nixpkgs attribute nixpkgs#temurin-bin-25 "
                    f"at nixpkgs rev {nixpkgs_rev} (enclosing nixpkgs flake "
                    f"nar_hash {nixpkgs_nar})."
                )
            else:  # jdk-classfile-api
                source_info = (
                    "Standard JDK 25 java.lang.classfile API provided by the "
                    "pinned temurin-jdk-25 package (nixpkgs#temurin-bin-25 "
                    f"at nixpkgs rev {nixpkgs_rev})."
                )
            version = source.get("version") or source.get("rev") or ""
            return {
                "SPDXID": f"SPDXRef-Package-{source_id}",
                "name": source_id,
                "versionInfo": version,
                "supplier": SBOM_SUPPLIERS[source_id],
                "downloadLocation": sbom_download_location(source),
                "filesAnalyzed": False,
                "licenseConcluded": normalize_spdx_license(source.get("license"))
                or "NOASSERTION",
                "licenseDeclared": normalize_spdx_license(source.get("license"))
                or "NOASSERTION",
                "copyrightText": "NOASSERTION",
                "sourceInfo": source_info,
            }
        checksum = real_source_digest(source)
        rev = source.get("rev")
        ref = source.get("ref")
        source_info = " ".join(
            part
            for part in (
                f"rev {rev}" if rev else "",
                f"ref {ref}" if ref else "",
            )
            if part
        ) or "see sources/manifest.json"
        version = source.get("version") or source.get("rev") or ""
        return {
            "SPDXID": f"SPDXRef-Package-{source_id}",
            "name": source_id,
            "versionInfo": version,
            "supplier": SBOM_SUPPLIERS[source_id],
            "downloadLocation": sbom_download_location(source),
            "filesAnalyzed": False,
            "checksums": [{"algorithm": "SHA256", "checksumValue": checksum}],
            "licenseConcluded": normalize_spdx_license(source.get("license"))
            or "NOASSERTION",
            "licenseDeclared": normalize_spdx_license(source.get("license"))
            or "NOASSERTION",
            "copyrightText": "NOASSERTION",
            "sourceInfo": source_info,
        }

    packages = [
        {
            "SPDXID": "SPDXRef-Package-ghc-jvm",
            "name": "ghc-jvm",
            "versionInfo": RELEASE_PROFILE["profile_id"],
            "supplier": "Person: Moritz Angermann (moritz@zw3rk.com)",
            "downloadLocation": "NOASSERTION",
            "filesAnalyzed": False,
            "checksums": [{"algorithm": "SHA256", "checksumValue": root_sha}],
            "licenseConcluded": "Apache-2.0",
            "licenseDeclared": "Apache-2.0",
            "copyrightText": "Copyright 2026 Moritz Angermann",
            "description": (
                "Reproducible GHC-JVM release (Goal 0019). The package "
                "checksum is the root component Merkle digest over the six "
                "component trees."
            ),
        },
    ]
    packages.extend(upstream_package(source_id) for source_id in SBOM_SOURCE_IDS)
    packages.append(
        {
            "SPDXID": "SPDXRef-Package-bouncycastle-bcprov",
            "name": "bouncycastle-bcprov",
            "versionInfo": bcprov["version"],
            "supplier": SBOM_SUPPLIERS["bouncycastle-bcprov"],
            "downloadLocation": bcprov["urls"][0],
            "filesAnalyzed": False,
            "checksums": [
                {"algorithm": "SHA256", "checksumValue": bcprov["sha256_hex"]}
            ],
            "licenseConcluded": "MIT",
            "licenseDeclared": "MIT",
            "copyrightText": "NOASSERTION",
            "sourceInfo": (
                "pinned Maven artifact org.bouncycastle:bcprov-jdk18on:1.83 "
                "parsed from nix/bcprov-1.83.nix"
            ),
        }
    )
    files = []
    for i, rel in enumerate(SBOM_FILES, start=1):
        files.append(
            {
                "SPDXID": f"SPDXRef-File-{i}",
                "fileName": rel,
                "checksums": [
                    {"algorithm": "SHA256", "checksumValue": sha256_file(ROOT / rel)}
                ],
                "licenseConcluded": "Apache-2.0",
                "copyrightText": "NOASSERTION",
            }
        )
    relationships = [
        {
            "spdxElementId": "SPDXRef-DOCUMENT",
            "relatedSpdxElement": "SPDXRef-Package-ghc-jvm",
            "relationshipType": "DESCRIBES",
        }
    ]
    for pkg in packages[1:]:
        relationships.append(
            {
                "spdxElementId": "SPDXRef-Package-ghc-jvm",
                "relatedSpdxElement": pkg["SPDXID"],
                "relationshipType": "DEPENDS_ON",
            }
        )
    for entry in files:
        relationships.append(
            {
                "spdxElementId": "SPDXRef-Package-ghc-jvm",
                "relatedSpdxElement": entry["SPDXID"],
                "relationshipType": "CONTAINS",
            }
        )
    return {
        "spdxVersion": SPDX_VERSION,
        "dataLicense": SPDX_DATA_LICENSE,
        "SPDXID": SPDX_ID,
        "name": SPDX_NAME,
        "documentNamespace": f"{SPDX_NAMESPACE_BASE}/{root_sha}",
        "creationInfo": {
            "created": SPDX_CREATED,
            "creators": SPDX_CREATORS,
            "licenseListVersion": SPDX_LICENSE_LIST_VERSION,
        },
        "packages": packages,
        "files": files,
        "relationships": relationships,
    }


# ---------------------------------------------------------------------------
# Patch inventory and backend/RTS import audit


def patch_group_for(rel: str) -> tuple[str, dict]:
    """(group, contract) for one file tracked under patches/ghc/.

    Raises ``ValueError`` for any file that falls into an unknown group (L4):
    a new patch directory must gain an explicit group contract here rather
    than silently inheriting a default.
    """
    parts = rel.split("/")
    head = parts[2] if len(parts) > 3 else "top-level"
    if head in PATCH_GROUPS:
        return head, PATCH_GROUPS[head]
    if head == "top-level":
        return head, DEFAULT_PATCH_GROUP
    raise ValueError(
        f"patches/ghc file {rel!r} falls into unknown patch group {head!r}; "
        f"add an explicit PATCH_GROUPS contract (L4)"
    )


def file_purpose(rel: str, text: str) -> str:
    """One-line purpose for a patch file (M6).

    Extracted from the file's first docstring/comment line: the first
    meaningful non-empty line with comment markers (``#``, ``--``, ``//``,
    ``<!--``) and string delimiters stripped. Shebang, SPDX/license header,
    and encoding lines are skipped so the purpose names what the file does,
    not its boilerplate. Falls back to the module/file stem when the file
    carries no docstring or comment line.
    """
    for raw_line in text.splitlines():
        line = raw_line.strip()
        if not line:
            continue
        for marker in ("<!--", "//", "--", "#"):
            if line.startswith(marker):
                line = line[len(marker):].strip()
                break
        line = line.strip("\"'").strip()
        if line in ("", "r", "u"):
            continue
        lowered = line.lower()
        if lowered.startswith("!") or lowered.startswith("spdx-") or lowered.startswith(
            "coding"
        ):
            continue
        if len(line) > 200:
            line = line[:197] + "..."
        if line:
            return line
    return Path(rel).stem


def build_patch_inventory() -> dict:
    entries = []
    for rel in git_ls_files_cached("patches/ghc"):
        group, contract = patch_group_for(rel)
        full = ROOT / rel
        text = full.read_text(encoding="utf-8")
        lines = len(text.splitlines())
        entries.append(
            {
                "path": rel,
                "group": group,
                "purpose": file_purpose(rel, text),
                "upstream_status": contract["classification"],
                "version_scope": PATCH_VERSION_SCOPE,
                "lines": lines,
                "sha256": sha256_file(full),
                "owner": PATCH_OWNER,
                "invariant": contract["invariant"],
                "classification": contract["classification"],
                "rebase_strategy": contract["rebase"],
            }
        )
    groups: dict[str, list[dict]] = {}
    for entry in entries:
        groups.setdefault(entry["group"], []).append(entry)
    return {"entries": entries, "groups": sorted(groups), "total_files": len(entries)}


def audit_backend_rts_ghc_imports() -> dict:
    """Audit GHC module imports under jvm/compiler, jvm/rts, native-hs.

    Detection uses the L1 pattern (every ``import GHC.*`` line, including
    ``qualified`` and ``{-# SOURCE #-}`` forms). Each match is classified:
    boot-library surface modules admitted by the boot libraries are the
    compiled-program surface, not compiler internals; only other ``GHC.*``
    modules count as compiler-internal. Java imports of GHC packages are
    always compiler-internal (no such packages exist in the RTS/compiler).
    """
    per_dir: dict[str, dict[str, list[str]]] = {}
    for rel_dir in ("jvm/compiler", "jvm/rts", "native-hs"):
        internal: list[str] = []
        surface: list[str] = []
        for rel in git_ls_files_cached(rel_dir):
            if not (rel.endswith(".hs") or rel.endswith(".java")):
                continue
            try:
                text = (ROOT / rel).read_text(encoding="utf-8")
            except (UnicodeDecodeError, OSError):
                continue
            if rel.endswith(".hs"):
                for match in HS_GHC_INTERNAL_RE.finditer(text):
                    # The L1 pattern's leading ^\s* can start the match on a
                    # blank line above the import, so attribute the hit by the
                    # match END (right after the literal "GHC."), which always
                    # sits on the import line itself.
                    lineno = text[: match.end()].count("\n") + 1
                    line = text.splitlines()[lineno - 1].strip()
                    module = _ghc_module_of_import(line)
                    record = f"{rel}:{lineno}:{line}"
                    if _is_boot_library_surface(module):
                        surface.append(record)
                    else:
                        internal.append(record)
            if rel.endswith(".java"):
                for lineno, line in enumerate(text.splitlines(), start=1):
                    if JAVA_GHC_INTERNAL_RE.match(line):
                        internal.append(f"{rel}:{lineno}:{line.strip()}")
        per_dir[rel_dir] = {"internal": internal, "surface": surface}
    total = sum(len(v["internal"]) for v in per_dir.values())
    surface_total = sum(len(v["surface"]) for v in per_dir.values())
    return {
        "per_dir": {
            k: {"internal": len(v["internal"]), "surface": len(v["surface"])}
            for k, v in per_dir.items()
        },
        "hits": {k: v["internal"] for k, v in per_dir.items()},
        "surface_hits": {k: v["surface"] for k, v in per_dir.items()},
        "surface_total": surface_total,
        "total": total,
    }


# ---------------------------------------------------------------------------
# Markdown rendering


def render_patch_inventory(inventory: dict, audit: dict) -> str:
    lines = [
        "# Patch Inventory (Goal 0019)",
        "",
        "Machine-generated by `scripts/build_release_manifest.py` from live",
        "tracked files under `patches/ghc/`. Every entry records the file's",
        "current SHA-256 digest; `--check` refuses any drift byte-for-byte.",
        "Line counts are newline counts (`len(text.splitlines())`) over the",
        "UTF-8 decoded file text.",
        "",
        f"- total tracked files: `{inventory['total_files']}`",
        f"- owner: `{PATCH_OWNER}`",
        f"- version scope: `{PATCH_VERSION_SCOPE}`",
        "- GHC compiler-internal imports in `jvm/compiler/`, `jvm/rts/`,",
        f"  `native-hs/`: `{audit['total']}` "
        "(boot-library surface imports in fixtures do not count;",
        f"  `{audit['surface_total']}` such surface imports observed)",
        "",
        "## Group contracts",
        "",
        "| group | invariant | classification | rebase strategy |",
        "|---|---|---|---|",
    ]
    for group in inventory["groups"]:
        first = next(e for e in inventory["entries"] if e["group"] == group)
        lines.append(
            f"| {group} | {first['invariant']} | {first['classification']} "
            f"| {first['rebase_strategy']} |"
        )
    lines += ["", "## Files", ""]
    by_group: dict[str, list[dict]] = {}
    for entry in inventory["entries"]:
        by_group.setdefault(entry["group"], []).append(entry)
    for group in inventory["groups"]:
        lines += [f"### {group}/", ""]
        for entry in by_group[group]:
            lines.append(
                f"- `{entry['path']}` lines:`{entry['lines']}` "
                f"sha256:`{entry['sha256']}` owner:`{entry['owner']}` "
                f"invariant:`{entry['invariant']}` "
                f"classification:`{entry['classification']}` "
                f"upstream_status:`{entry['upstream_status']}` "
                f"version_scope:`{entry['version_scope']}` "
                f"purpose:`{entry['purpose']}`"
            )
    lines += [
        "",
        "## Backend/RTS compiler-internal import audit",
        "",
        "Haskell imports of GHC modules under `jvm/compiler/`, `jvm/rts/`, and",
        "`native-hs/` (tracked `.hs` files) are detected with the L1 pattern",
        "`^\\s*import\\s+(?:qualified\\s+)?(?:\\{-#\\s*SOURCE\\s*#-\\}\\s+)?GHC\\.`",
        "and classified: boot-library surface modules admitted by the boot",
        "libraries are the compiled-program surface, not compiler internals.",
        "Java imports of GHC packages under the same trees (tracked `.java`",
        "files, line-anchored) are always compiler-internal.",
        "",
    ]
    for rel_dir in ("jvm/compiler", "jvm/rts", "native-hs"):
        hits = audit["hits"][rel_dir]
        lines.append(f"- `{rel_dir}`: `{len(hits)}` compiler-internal hits")
        for hit in hits:
            lines.append(f"  - `{hit}`")
    lines += [
        "",
        f"ghc_internal_imports_in_backend_rts: `{audit['total']}`",
        f"ghc_surface_imports_in_backend_rts: `{audit['surface_total']}`",
        "",
    ]
    return "\n".join(lines)


def render_drill_markdown(drill: dict) -> str:
    pos = drill["positive_leg"]
    neg = drill["negative_leg"]
    lines = [
        "# Next-GHC Version-Adapter Drill (Goal 0019)",
        "",
        "Executable maintenance-model drill for INV-COMP-002: a structured",
        f"`{DRILL_GHC_VERSION}` drifted STG input AST is translated",
        "field-by-field through the thin `adapt_ghc916_preview_to_jstg(...)`",
        "adapter into a complete JSTG document and validated with the real",
        "repository JSTG validator (`jstg2/validate.py`). A single-field",
        "variant input must validate under a different digest, proving the",
        "adapter genuinely translates its input. An unmapped experimental",
        "construct must be refused fail-closed through the real adapter text",
        "classifier (`patches/ghc/adapter/refuse.py`). The drill is",
        "adapter-only: `jvm/compiler/` and `jvm/rts/` require zero changes.",
        "",
        "## Drill specification",
        "",
        f"- adapter function: `{drill['adapter_function']}` in `{drill['adapter_code']}`",
        f"- validator: `{drill['validator_code']}` (real JSTG v2 validator)",
        f"- text classifier: `{drill['classifier_code']}`",
        "- pinned post-unarise fixture `jstg2/fixtures/pos.C5Unar-O0.json`:",
        "  structural reference for the translator code only, never read at runtime",
        "",
        "## Drift table (simulated 9.16 post-unarise changes)",
        "",
        "| id | 9.16 shape | adapter action |",
        "|---|---|---|",
    ]
    for row in drill["drift_table"]:
        lines.append(f"| {row['id']} | {row['ghc_916_shape']} | {row['adapter_action']} |")
    lines += [
        "",
        "## 9.16 primop renames",
        "",
    ]
    for old, new in drill["primop_map_v916"].items():
        lines.append(f"- `{old}` maps to `{new}`")
    lines += [
        "",
        "## Leg A: positive input-driven adaptation",
        "",
        f"- canonical JSTG sha256: `{pos['canonical_sha256']}` "
        f"({pos['canonical_bytes']} bytes)",
        f"- two adapter runs byte-identical: `{pos['runs_byte_identical']}`",
        f"- real-validator errors: `{pos['validation_error_count']}`",
    ]
    for err in pos["validation_errors"]:
        lines.append(f"  - `{err}`")
    lines += [
        f"- sensitivity variant ({pos['variant_description']}):",
        f"  sha256 `{pos['variant_sensitivity_sha256']}`,",
        f"  validation errors `{pos['variant_validation_error_count']}`,",
        f"  digests differ `{pos['sensitivity_digests_differ']}`",
        f"- backend/RTS files modified: `{pos['backend_rts_files_modified']}`",
        f"- leg verdict valid: `{pos['valid']}`",
        "",
        "## Leg B: negative unmapped-construct refusal",
        "",
        f"- input primop: `{neg['input_primop']}`",
        f"- negative dump sha256: `{neg['negative_dump_sha256']}`",
        f"- forms extracted by the real adapter classifier: `{', '.join(neg['forms_extracted_by_adapter_classifier'])}`",
        f"- unmapped form visible to classifier: `{neg['unmapped_form_visible_to_classifier']}`",
        f"- classification verdict: `{neg['classification']['verdict']}`",
        f"- classification reason: `{neg['classification']['reason']}`",
        f"- classification unclassified forms: `{', '.join(neg['classification']['unclassified_forms'])}`",
        f"- adapter ValueError on unmapped primop: `{neg['adapter_value_error_on_unmapped_primop']}`",
        f"- refused: `{neg['refused']}`",
        f"- diagnostic: `{neg['diagnostic']}`",
        "",
    ]
    return "\n".join(lines)


# ---------------------------------------------------------------------------
# Fail-closed validation


def _check_hex64(value) -> bool:
    return isinstance(value, str) and bool(HEX64_RE.match(value))


def validate_release_bundle(manifest: dict, sbom: dict) -> list[str]:
    """Fail closed on any invalid hash, missing file, failed drill, or broken cross-reference."""
    problems: list[str] = []

    if manifest.get("spec") != SPEC_VERSION:
        problems.append(f"spec is {manifest.get('spec')!r}, want {SPEC_VERSION!r}")
    if manifest.get("release_profile") != RELEASE_PROFILE:
        problems.append("release_profile binding drifted from the Goal 0019 profile")

    # Pinned sources: live bindings.
    live_doc = read_sources_manifest()
    pinned = manifest.get("pinned_sources", {})
    if pinned.get("manifest_sha256") != sha256_file(ROOT / "sources" / "manifest.json"):
        problems.append("sources/manifest.json digest does not match the live manifest")
    live_by_id = {s["id"]: s for s in live_doc["sources"]}
    for entry in pinned.get("sources", []):
        live = live_by_id.get(entry.get("id"))
        if live is None:
            problems.append(f"pinned source {entry.get('id')} vanished from the live manifest")
            continue
        for key in ("origin", "ref", "rev", "version", "license"):
            if entry.get(key) != live.get(key):
                problems.append(
                    f"pinned source {entry.get('id')} field {key} drifted from live manifest"
                )

    # Normative artifacts: existence plus live digests.
    for entry in manifest.get("normative_artifacts", []):
        rel = entry.get("path")
        full = ROOT / rel if rel else None
        if not rel or full is None or not full.is_file():
            problems.append(f"normative artifact missing: {rel}")
            continue
        live = sha256_file(full)
        if entry.get("sha256") != live:
            problems.append(f"normative artifact hash mismatch: {rel}")
        elif not _check_hex64(entry.get("sha256")):
            problems.append(f"normative artifact hash malformed: {rel}")

    # Component trees: recompute live and compare the compact summaries.
    live_trees = build_component_trees()
    for rel_dir, tree in manifest.get("component_trees", {}).items():
        live = live_trees.get(rel_dir)
        if live is None:
            problems.append(f"component tree vanished from live recomputation: {rel_dir}")
            continue
        if tree.get("file_count") != live["file_count"]:
            problems.append(f"component tree file count mismatch: {rel_dir}")
        if tree.get("total_bytes") != live["total_bytes"]:
            problems.append(f"component tree byte total mismatch: {rel_dir}")
        if tree.get("tree_sha256") != live["tree_sha256"]:
            problems.append(f"component tree digest mismatch: {rel_dir}")
        elif not _check_hex64(tree.get("tree_sha256")):
            problems.append(f"component tree digest malformed: {rel_dir}")
        if set(tree) - {"file_count", "total_bytes", "tree_sha256"}:
            problems.append(
                f"component tree record carries unexpected keys: {rel_dir}"
            )
    if set(manifest.get("component_trees", {})) != set(COMPONENT_DIRS):
        problems.append("component tree directory set drifted")

    # Root digest cross-reference.
    if manifest.get("root_tree_sha256") != root_tree_digest(live_trees):
        problems.append("root_tree_sha256 does not match the live component trees")
    elif not _check_hex64(manifest.get("root_tree_sha256")):
        problems.append("root_tree_sha256 malformed")

    # Serialization determinism (M2): internal consistency plus a live pass.
    det = manifest.get("manifest_serialization_determinism", {})
    if det.get("serialization_deterministic") is not True:
        problems.append("manifest_serialization_determinism reports not deterministic")
    if det.get("pass1_sha256") != det.get("pass2_sha256"):
        problems.append("serialization determinism passes disagree")
    if not _check_hex64(det.get("pass1_sha256")) or not _check_hex64(
        det.get("pass2_sha256")
    ):
        problems.append("serialization determinism pass digests malformed")
    if not isinstance(det.get("scope_note"), str) or not det.get("scope_note"):
        problems.append("serialization determinism scope note missing")
    live_pass = archive_pass_digest()
    if live_pass != det.get("pass1_sha256"):
        problems.append("live recomputed archive digest does not match the recorded pass")

    # Security scan: rescan live and require agreement.
    live_scan = build_security_scan()
    recorded_scan = manifest.get("security_and_credential_scan", {})
    if recorded_scan.get("clean") is not True or recorded_scan.get("findings"):
        problems.append("recorded credential scan is not clean")
    if live_scan["findings"] or not live_scan["clean"]:
        problems.append(f"live credential rescan found {len(live_scan['findings'])} findings")
    if recorded_scan.get("pattern_digest") != live_scan["pattern_digest"]:
        problems.append("credential scan pattern set drifted")
    if recorded_scan.get("scanned_directories") != live_scan["scanned_directories"]:
        problems.append("credential scan directory set drifted")
    if recorded_scan.get("scanned_file_count") != live_scan["scanned_file_count"]:
        problems.append("credential scan file count drifted")
    # MEDIUM-3: separately scan the generated docs/release/* strings. These
    # files are generated output, never tracked input trees, so they are not
    # part of SECRET_SCAN_DIRS / scanned_file_count.
    for rel in (
        "docs/release/RELEASE-MANIFEST.json",
        "docs/release/SBOM.spdx.json",
        "docs/release/PATCH-INVENTORY.md",
        "docs/release/NEXT-GHC-ADAPTER-DRILL.md",
    ):
        full = ROOT / rel
        if not full.is_file():
            continue
        try:
            generated_text = full.read_bytes().decode("utf-8", errors="replace")
        except OSError:
            continue
        for rx in SECRET_RES:
            if rx.search(generated_text):
                problems.append(
                    f"generated release document matches credential pattern: {rel}"
                )
                break

    # Adapter drill.
    problems.extend(validate_adapter_drill(manifest.get("next_ghc_adapter_drill", {})))

    # SBOM shape.
    if sbom.get("spdxVersion") != SPDX_VERSION:
        problems.append(f"SBOM spdxVersion is {sbom.get('spdxVersion')!r}, want {SPDX_VERSION!r}")
    if sbom.get("dataLicense") != SPDX_DATA_LICENSE:
        problems.append("SBOM dataLicense drifted")
    if sbom.get("SPDXID") != SPDX_ID:
        problems.append("SBOM SPDXID drifted")
    if sbom.get("name") != SPDX_NAME:
        problems.append("SBOM name drifted")
    if sbom.get("documentNamespace") != f"{SPDX_NAMESPACE_BASE}/{manifest.get('root_tree_sha256')}":
        problems.append("SBOM documentNamespace drifted (must carry the root tree digest)")
    created = sbom.get("creationInfo", {})
    if created.get("created") != SPDX_CREATED:
        problems.append("SBOM creationInfo.created drifted (must stay fixed)")
    if created.get("creators") != SPDX_CREATORS:
        problems.append("SBOM creators drifted")
    if created.get("licenseListVersion") != SPDX_LICENSE_LIST_VERSION:
        problems.append("SBOM licenseListVersion drifted")

    by_spdx = {p.get("SPDXID"): p for p in sbom.get("packages", [])}
    want_packages = ["SPDXRef-Package-ghc-jvm"] + [
        f"SPDXRef-Package-{source_id}" for source_id in SBOM_SOURCE_IDS
    ] + ["SPDXRef-Package-bouncycastle-bcprov"]
    if set(by_spdx) != set(want_packages):
        problems.append(
            f"SBOM package set drifted: have {sorted(by_spdx)}, want {sorted(want_packages)}"
        )
    # MEDIUM-2: the three nixpkgs-attribute packages omit checksums (their
    # nar_hash is the enclosing nixpkgs tree hash); every other package
    # (ghc-jvm, the six upstream content-hash packages, and bcprov)
    # requires non-empty 64-hex SHA256 checksums.
    for spdx_id in want_packages:
        pkg = by_spdx.get(spdx_id)
        if pkg is None:
            problems.append(f"SBOM package missing: {spdx_id}")
            continue
        if spdx_id in SBOM_SPDX_IDS_WITHOUT_CHECKSUMS:
            if "checksums" in pkg:
                problems.append(
                    f"SBOM package must omit checksums (enclosing nixpkgs hash): {spdx_id}"
                )
            continue
        checksums = pkg.get("checksums", [])
        if not checksums:
            problems.append(f"SBOM package has empty checksums: {spdx_id}")
            continue
        for checksum in checksums:
            if checksum.get("algorithm") != "SHA256" or not _check_hex64(
                checksum.get("checksumValue")
            ):
                problems.append(f"SBOM package checksum invalid: {spdx_id}")
    root_pkg = by_spdx.get("SPDXRef-Package-ghc-jvm")
    if root_pkg is not None:
        if root_pkg.get("supplier") != "Person: Moritz Angermann (moritz@zw3rk.com)":
            problems.append("SBOM root package supplier drifted")
        root_checks = [c.get("checksumValue") for c in root_pkg.get("checksums", [])]
        if manifest.get("root_tree_sha256") not in root_checks:
            problems.append("SBOM root package checksum is not the root component Merkle digest")
    for spdx_id, pkg in by_spdx.items():
        if spdx_id != "SPDXRef-Package-ghc-jvm" and pkg.get("supplier") == (
            "Person: Moritz Angermann (moritz@zw3rk.com)"
        ):
            problems.append(f"SBOM upstream package misattributes supplier: {spdx_id}")
    # Upstream bindings must match the live manifest; checksums must be the
    # real entry digests, never invented. Nixpkgs-attribute packages carry
    # no checksum (checked above); their sourceInfo must state the nixpkgs
    # attribute provenance truthfully instead.
    nixpkgs_live = live_by_id.get("nixpkgs", {})
    for source_id in SBOM_SOURCE_IDS:
        pkg = by_spdx.get(f"SPDXRef-Package-{source_id}")
        live = live_by_id.get(source_id)
        if pkg is None or live is None:
            continue
        want_version = live.get("version") or live.get("rev") or ""
        if pkg.get("versionInfo") != want_version:
            problems.append(f"SBOM {source_id} versionInfo drifted from sources/manifest.json")
        want_license = normalize_spdx_license(live.get("license")) or "NOASSERTION"
        if live.get("license") and pkg.get("licenseConcluded") != want_license:
            problems.append(f"SBOM {source_id} license drifted from sources/manifest.json")
        if pkg.get("licenseDeclared") != want_license and live.get("license"):
            problems.append(f"SBOM {source_id} licenseDeclared drifted from sources/manifest.json")
        want_download = sbom_download_location(live)
        if pkg.get("downloadLocation") != want_download:
            problems.append(f"SBOM {source_id} downloadLocation drifted (want {want_download!r})")
        want_supplier = SBOM_SUPPLIERS.get(source_id)
        if want_supplier and pkg.get("supplier") != want_supplier:
            problems.append(f"SBOM {source_id} supplier drifted (want {want_supplier!r})")
        if source_id in SBOM_NIXPKGS_ATTR_SOURCE_IDS:
            source_info = pkg.get("sourceInfo") or ""
            if source_id == "bootstrap-ghc":
                if (
                    "nixpkgs#haskell.compiler.ghc984" not in source_info
                    or str(nixpkgs_live.get("rev")) not in source_info
                    or str(nixpkgs_live.get("nar_hash")) not in source_info
                ):
                    problems.append(f"SBOM {source_id} sourceInfo is not truthful")
            elif source_id == "jdk25":
                if (
                    "nixpkgs#temurin-bin-25" not in source_info
                    or str(nixpkgs_live.get("rev")) not in source_info
                    or str(nixpkgs_live.get("nar_hash")) not in source_info
                ):
                    problems.append(f"SBOM {source_id} sourceInfo is not truthful")
            else:  # jdk-classfile-api
                if (
                    "java.lang.classfile" not in source_info
                    or "nixpkgs#temurin-bin-25" not in source_info
                    or str(nixpkgs_live.get("rev")) not in source_info
                ):
                    problems.append(f"SBOM {source_id} sourceInfo is not truthful")
            # No checksum assertion for these three: they must omit checksums.
            continue
        want_checksum = real_source_digest(live)
        values = [c.get("checksumValue") for c in pkg.get("checksums", [])]
        if want_checksum not in values:
            problems.append(f"SBOM {source_id} checksum is not the real entry digest")
    bcprov_pkg = by_spdx.get("SPDXRef-Package-bouncycastle-bcprov")
    if bcprov_pkg is not None:
        try:
            live_bcprov = read_bcprov_pin()
        except ValueError as exc:
            problems.append(f"bcprov pin unreadable: {exc}")
        else:
            values = [c.get("checksumValue") for c in bcprov_pkg.get("checksums", [])]
            if live_bcprov["sha256_hex"] not in values:
                problems.append("SBOM bcprov checksum is not the nix pin digest")
            if bcprov_pkg.get("downloadLocation") not in live_bcprov["urls"]:
                problems.append("SBOM bcprov downloadLocation is not the nix pin URL")
            if bcprov_pkg.get("versionInfo") != live_bcprov["version"]:
                problems.append("SBOM bcprov versionInfo drifted from the nix pin")

    sbom_files = {f.get("fileName"): f for f in sbom.get("files", [])}
    normative = {a["path"]: a["sha256"] for a in manifest.get("normative_artifacts", [])}
    for rel in SBOM_FILES:
        entry = sbom_files.get(rel)
        if entry is None:
            problems.append(f"SBOM file entry missing: {rel}")
            continue
        live = sha256_file(ROOT / rel) if (ROOT / rel).is_file() else None
        values = [c.get("checksumValue") for c in entry.get("checksums", [])]
        if not values:
            problems.append(f"SBOM file entry has empty checksums: {rel}")
        if live is None or live not in values:
            problems.append(f"SBOM file checksum mismatch: {rel}")
        if entry.get("licenseConcluded") != "Apache-2.0":
            problems.append(f"SBOM file license drifted: {rel}")
        if rel in normative and normative[rel] not in values:
            problems.append(f"SBOM/manifest cross-reference broken for file: {rel}")
    for entry in sbom.get("files", []):
        if not entry.get("checksums"):
            problems.append(
                f"SBOM file entry has empty checksums: {entry.get('fileName')}"
            )
        for checksum in entry.get("checksums", []):
            if checksum.get("algorithm") != "SHA256" or not _check_hex64(
                checksum.get("checksumValue")
            ):
                problems.append(f"SBOM file checksum malformed: {entry.get('fileName')}")

    rels = sbom.get("relationships", [])
    rel_types = {(r.get("spdxElementId"), r.get("relationshipType")) for r in rels}
    if ("SPDXRef-DOCUMENT", "DESCRIBES") not in rel_types:
        problems.append("SBOM is missing the DOCUMENT DESCRIBES relationship")
    depends_on = {
        r.get("relatedSpdxElement")
        for r in rels
        if r.get("relationshipType") == "DEPENDS_ON"
    }
    for spdx_id in want_packages[1:]:
        if spdx_id not in depends_on:
            problems.append(f"SBOM is missing DEPENDS_ON for {spdx_id}")
    contains = {
        r.get("relatedSpdxElement")
        for r in rels
        if r.get("relationshipType") == "CONTAINS"
    }
    for entry in sbom.get("files", []):
        if entry.get("SPDXID") not in contains:
            problems.append(
                f"SBOM is missing CONTAINS for {entry.get('fileName')}"
            )

    return problems


# ---------------------------------------------------------------------------
# Write / check entry points


def build_bundle() -> tuple[dict, dict, str, str]:
    """Build the full release bundle in memory (manifest, SBOM, inventory, drill)."""
    manifest = build_manifest()
    sbom = build_sbom(manifest)
    inventory = build_patch_inventory()
    audit = audit_backend_rts_ghc_imports()
    if audit["total"] != 0:
        raise SystemExit(
            "refusing to write: GHC compiler-internal imports found in "
            f"backend/RTS: {audit['total']}"
        )
    drill_md = render_drill_markdown(manifest["next_ghc_adapter_drill"])
    inventory_md = render_patch_inventory(inventory, audit)
    return manifest, sbom, inventory_md, drill_md


#: Historical entry-point name; identical to ``build_bundle``.
build_all = build_bundle


def check_reports() -> list[str]:
    problems: list[str] = []
    for path in (MANIFEST_PATH, SBOM_PATH, INVENTORY_PATH, DRILL_PATH):
        if not path.is_file():
            problems.append(f"missing {path.relative_to(ROOT)}")
    if problems:
        return problems
    manifest, sbom, inventory_md, drill_md = build_bundle()
    fresh_manifest = canonical_json_bytes(manifest)
    fresh_sbom = canonical_json_bytes(sbom)
    if MANIFEST_PATH.read_bytes() != fresh_manifest:
        problems.append("RELEASE-MANIFEST.json differs from freshly generated output")
    if SBOM_PATH.read_bytes() != fresh_sbom:
        problems.append("SBOM.spdx.json differs from freshly generated output")
    if INVENTORY_PATH.read_text(encoding="utf-8") != inventory_md:
        problems.append("PATCH-INVENTORY.md differs from freshly generated output")
    if DRILL_PATH.read_text(encoding="utf-8") != drill_md:
        problems.append("NEXT-GHC-ADAPTER-DRILL.md differs from freshly generated output")
    if problems:
        return problems
    disk_manifest = json.loads(MANIFEST_PATH.read_text(encoding="utf-8"))
    disk_sbom = json.loads(SBOM_PATH.read_text(encoding="utf-8"))
    problems.extend(validate_release_bundle(disk_manifest, disk_sbom))
    return problems


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    group = parser.add_mutually_exclusive_group(required=True)
    group.add_argument("--write", action="store_true", help="regenerate all four release documents")
    group.add_argument("--check", action="store_true", help="verify documents byte-for-byte")
    args = parser.parse_args(argv)
    if args.write:
        manifest, sbom, inventory_md, drill_md = build_bundle()
        problems = validate_release_bundle(manifest, sbom)
        if problems:
            for p in problems:
                print(f"build_release_manifest: {p}", file=sys.stderr)
            return 1
        RELEASE_DIR.mkdir(parents=True, exist_ok=True)
        MANIFEST_PATH.write_bytes(canonical_json_bytes(manifest))
        SBOM_PATH.write_bytes(canonical_json_bytes(sbom))
        INVENTORY_PATH.write_text(inventory_md, encoding="utf-8")
        DRILL_PATH.write_text(drill_md, encoding="utf-8")
        for path in (MANIFEST_PATH, SBOM_PATH, INVENTORY_PATH, DRILL_PATH):
            print(f"wrote {path.relative_to(ROOT)}")
        return 0
    problems = check_reports()
    for p in problems:
        print(f"build_release_manifest --check: {p}", file=sys.stderr)
    if not problems:
        print("build_release_manifest --check: OK")
    return 1 if problems else 0


if __name__ == "__main__":
    sys.exit(main())
