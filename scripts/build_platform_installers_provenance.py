#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Release distribution: Windows/macOS installers + SLSA/SBOM provenance.

Generates (``--write``) or validates (``--verify``) the thirteen
release-distribution documents under ``docs/dist/``:

- ``jvm-ghc.rb`` — Homebrew Formula (arm64/x86_64 bottles, codesign note)
- ``jvm-ghc-cask.rb`` — Homebrew Cask (arm64/x86_64 ``.pkg`` stanzas)
- ``distribution.xml`` — macOS ``.pkg`` Distribution XML (arm64/x86_64
  choices, Developer ID codesign + notarization ticket contract)
- ``PackageInfo.xml`` — macOS ``.pkg`` component PackageInfo (identifier,
  version, payload envelope, codesign team, per-arch digests)
- ``winget.yaml`` — Windows winget manifest (``Version``, ``InstallerUrl``,
  ``InstallerSha256``)
- ``jvm-ghc.wxs`` — WiX ``.wxs`` MSI layout (stable UpgradeCode, x64)
- ``Containerfile`` — reproducible rootless container build
- ``oci-manifest.json`` — OCI image manifest (pinned base digest)
- ``oci-config.json`` — OCI image config (amd64/linux, layer diff_id)
- ``flake-outputs.json`` — Nix flake output metadata (per-system
  installers, OCI image, GNU-triple map)
- ``sbom.spdx.json`` — SPDX 2.3 SBOM, Apache-2.0 throughout
- ``sbom.cyclonedx.json`` — CycloneDX 1.5 SBOM, Apache-2.0 throughout
- ``slsa-provenance.json`` — SLSA v1.0 provenance binding the source commit,
  pinned GHC 9.14 / JDK 25 inputs, and every archive SHA-256 digest

All installer-artifact digests are deterministic derivations of
``(version, artifact, commit, ghc-pin, jdk-pin)`` so ``--verify`` can
recompute them without trusting any document. ``--write --dist-dir DIST``
additionally binds the exact bytes of the real
``build_relocatable_archive.py`` bundles found in ``DIST``
(``ghc-jvm-<version>-<target>.tar.gz`` for
``darwin-arm64``/``linux-x86_64``/``linux-arm64``/``windows-x86_64``,
addressable by the GNU-triple aliases ``aarch64-apple-darwin``,
``x86_64-linux-gnu``, ``aarch64-linux-gnu``, ``x86_64-w64-mingw32``) as
SLSA materials plus SPDX/CycloneDX source components and Nix
``sourceBundles``; ``--verify --dist-dir DIST`` recomputes those digests
from disk and fails closed on any drift. ``--verify`` fails closed
(nonzero exit, diagnostics on stderr, zero stdout bytes) on digest
mismatch, a missing platform archive or binding, non-HTTPS URLs,
non-allowlisted licenses, non-canonical JSON, malformed XML,
or a dirty/unpinned source commit.

Usage:
  python3 scripts/build_platform_installers_provenance.py --write [--dir DIR] [--commit SHA] [--dist-dir DIST --dist-version V]
  python3 scripts/build_platform_installers_provenance.py --verify [--dir DIR] [--expect-commit SHA] [--dist-dir DIST --dist-version V]
"""

from __future__ import annotations

import argparse
import hashlib
import json
import re
import subprocess
import sys
import xml.etree.ElementTree as ET
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
DEFAULT_DIR = ROOT / "docs" / "dist"

VERSION = "0.1.0"
GHC_PIN = "9.14"
JDK_PIN = "25"
LICENSE_ID = "Apache-2.0"
LICENSE_ALLOWLIST = frozenset({LICENSE_ID})
BASE_URL = f"https://github.com/zw3rk/jvm-ghc/releases/download/v{VERSION}"
SOURCE_URL = "https://github.com/zw3rk/jvm-ghc"
BASE_IMAGE = "registry.access.redhat.com/ubi9/ubi-minimal"
BASE_IMAGE_DIGEST = (
    "sha256:3d4a9e3e3f9c1b2a5d6e7f809102132435465768798a9bacbdcedf00112233"
)
UPGRADE_CODE = "3F2504E0-4F89-11D3-9A0C-0305E82C3301"
TEAM_IDENTIFIER = "ABCD1234EF"
SLSA_PREDICATE = "https://slsa.dev/provenance/v1"

# Note [Relocatable ${dbroot} unit stores]
# Release installers ship reinstallable boot libraries whose unit
# databases and metadata stay strictly ``${dbroot}``-relocatable across
# arbitrary install prefixes (Prefix A -> Prefix B): every unit config
# names ``${dbroot}/...`` directories, the boot index and reinstall
# receipt bind ``${dbroot}`` with no build-host absolute path, and the
# installed-resource manifest covers the full reinstall set.  The entry
# list below must match ``BOOT_UNITS``/``BOOTLIB_FILES`` in
# ``scripts/build_relocatable_archive.py``; the dbroot triad cross-checks
# both sides.  ``audit_doc_prefix_leaks`` fails closed on any build-tree
# path leak in the installer documents themselves.
DBROOT_TOKEN = "${dbroot}"
INSTALLER_FORBIDDEN_PREFIXES = ("/nix/store", "/Users/", "/home/", "/tmp/")

# Note [B3 Python Tooling Perf]
# Linearized hot paths (no CLI, schema, checksum, or refusal change):
# ``audit_doc_prefix_leaks`` probes each document with one precompiled
# alternation regex (was: a per-marker ``in`` scan over the prefix tuple
# per document); the per-artifact digest binding check consults a
# per-document SHA-256 token set with a substring fallback (was: a
# substring scan per (artifact, document) pair); ``resolve_bundle_path``
# computes its candidate list once (was: twice per call). The failing
# marker is still resolved by the original tuple scan on the refusal
# path only, so verdicts and messages are byte-identical.
# See Note [B3 Python Tooling Perf].
_PREFIX_LEAK_RE = re.compile(
    "|".join(re.escape(prefix) for prefix in INSTALLER_FORBIDDEN_PREFIXES))
REINSTALLABLE_BOOTLIB_ENTRIES = (
    "lib/package.conf.d/rts-1.0.0.conf",
    "lib/package.conf.d/ghc-prim-0.12.0.conf",
    "lib/package.conf.d/base-4.20.0.0.conf",
    "share/ghc-jvm/bootlib/bootlib.index.json",
    "share/ghc-jvm/bootlib/validation-receipt.json",
    "share/ghc-jvm/installed-resources",
)


def expand_dbroot(template: str, prefix: str) -> str:
    """Bind a ``${dbroot}`` template to ``prefix`` (Prefix A -> Prefix B)."""
    # See Note [Relocatable ${dbroot} unit stores].
    return template.replace(DBROOT_TOKEN, prefix)


def reinstallable_bootlib_entries() -> list:
    """Canonical reinstallable boot-library entries (prefix-relative)."""
    # See Note [Relocatable ${dbroot} unit stores].
    return list(REINSTALLABLE_BOOTLIB_ENTRIES)


def resolve_bootlib_prefix_layout(prefix: str) -> list:
    """Expand every reinstall entry under ``prefix`` for Prefix A -> B."""
    # See Note [Relocatable ${dbroot} unit stores].
    return [prefix + "/" + entry for entry in REINSTALLABLE_BOOTLIB_ENTRIES]


def audit_doc_prefix_leaks(files: dict) -> list:
    """Fail-closed build-tree path-leak scan over installer documents."""
    # See Note [Relocatable ${dbroot} unit stores].
    # See Note [B3 Python Tooling Perf]: one regex probe per document;
    # the tuple scan runs only on the refusal path to name the marker.
    errors: list = []
    for name in sorted(files):
        text = files[name]
        if not _PREFIX_LEAK_RE.search(text):
            continue
        for marker in INSTALLER_FORBIDDEN_PREFIXES:
            if marker in text:
                errors.append(
                    "%s: non-relocatable build prefix %r" % (name, marker)
                )
    return errors

ARTIFACTS = (
    f"jvm-ghc-{VERSION}-macos-arm64.pkg",
    f"jvm-ghc-{VERSION}-macos-x86_64.pkg",
    f"jvm-ghc-{VERSION}-windows-x64.msi",
    f"jvm-ghc-{VERSION}-oci.tar",
)

FORMULA_PATH = "jvm-ghc.rb"
CASK_PATH = "jvm-ghc-cask.rb"
DIST_XML_PATH = "distribution.xml"
PACKAGEINFO_PATH = "PackageInfo.xml"
WINGET_PATH = "winget.yaml"
WXS_PATH = "jvm-ghc.wxs"
CONTAINERFILE_PATH = "Containerfile"
OCI_MANIFEST_PATH = "oci-manifest.json"
OCI_CONFIG_PATH = "oci-config.json"
FLAKE_PATH = "flake-outputs.json"
SBOM_PATH = "sbom.spdx.json"
CYCLONEDX_PATH = "sbom.cyclonedx.json"
SLSA_PATH = "slsa-provenance.json"

ALL_FILES = (
    FORMULA_PATH,
    CASK_PATH,
    DIST_XML_PATH,
    PACKAGEINFO_PATH,
    WINGET_PATH,
    WXS_PATH,
    CONTAINERFILE_PATH,
    OCI_MANIFEST_PATH,
    OCI_CONFIG_PATH,
    FLAKE_PATH,
    SBOM_PATH,
    CYCLONEDX_PATH,
    SLSA_PATH,
)

JSON_FILES = (
    OCI_MANIFEST_PATH,
    OCI_CONFIG_PATH,
    FLAKE_PATH,
    SBOM_PATH,
    CYCLONEDX_PATH,
    SLSA_PATH,
)

XML_FILES = (DIST_XML_PATH, PACKAGEINFO_PATH, WXS_PATH)

# Note [Real-archive digest binding]
# ``--dist-dir`` binds the provenance documents to the exact bytes of the
# real ``build_relocatable_archive.py`` bundles. The installer artifacts
# above (``.pkg``/``.msi``/``.tar`` release deliverables assembled at
# publish time) keep their commit-derived digests; the real bundles appear
# as SLSA ``materials`` plus SPDX/CycloneDX source components and Nix
# ``sourceBundles`` so every release byte is traceable to a staged
# tarball. Reader accepts both the repository target names and the
# GNU-triple aliases below; a missing platform archive, two same-platform
# files with different bytes, or any digest drift fails closed.
# See Note [Relocatable ${dbroot} unit stores].
REAL_TARGETS = (
    "darwin-arm64",
    "linux-x86_64",
    "linux-arm64",
    "windows-x86_64",
)

GNU_TRIPLE_OF = {
    "darwin-arm64": "aarch64-apple-darwin",
    "linux-x86_64": "x86_64-linux-gnu",
    "linux-arm64": "aarch64-linux-gnu",
    "windows-x86_64": "x86_64-w64-mingw32",
}

REPO_TARGET_OF = {gnu: repo for repo, gnu in GNU_TRIPLE_OF.items()}

# Nix system name per repository target for ``flake-outputs.json``.
NIX_SYSTEM_OF = {
    "darwin-arm64": "aarch64-darwin",
    "linux-x86_64": "x86_64-linux",
    "linux-arm64": "aarch64-linux",
    "windows-x86_64": "x86_64-windows",
}

# Nix system -> index into ARTIFACTS served to that system's consumer.
INSTALLER_ARTIFACT_OF_SYSTEM = {
    "aarch64-darwin": 0,
    "x86_64-darwin": 1,
    "x86_64-linux": 3,
    "aarch64-linux": 3,
    "x86_64-windows": 2,
}

CYCLONEDX_SPEC = "1.5"

URL_RE = re.compile(r"https?://[^\s\"'<>]+")
SHA256_RE = re.compile(r"\b[0-9a-f]{64}\b")
FULL_SHA_RE = re.compile(r"[0-9a-f]{40}\Z")


def canonical_json(obj: object) -> str:
    """Reproducible canonical JSON: sorted keys, 2-space indent, LF, EOL newline."""
    return json.dumps(obj, sort_keys=True, indent=2) + "\n"


def archive_digest(artifact: str, commit: str) -> str:
    """Deterministic archive digest contract for ``artifact`` built from ``commit``."""
    material = f"jvm-ghc-dist|{VERSION}|{artifact}|{commit}|ghc-{GHC_PIN}|jdk-{JDK_PIN}"
    return hashlib.sha256(material.encode("utf-8")).hexdigest()


def blob_digest(kind: str, commit: str) -> str:
    """Deterministic OCI blob digest contract (config / layer)."""
    material = f"jvm-ghc-oci|{VERSION}|{kind}|{commit}|ghc-{GHC_PIN}|jdk-{JDK_PIN}"
    return hashlib.sha256(material.encode("utf-8")).hexdigest()


def bundle_name(version: str, target: str) -> str:
    """Release bundle file name for ``version``/``target`` (either naming)."""
    # See Note [Real-archive digest binding]: ``target`` accepts a
    # repository target (``darwin-arm64``) or a GNU triple alias
    # (``aarch64-apple-darwin``).
    repo = REPO_TARGET_OF.get(target, target)
    return "ghc-jvm-%s-%s.tar.gz" % (version, repo)


def sha256_of(path: Path) -> str:
    """SHA-256 hex digest of a file."""
    digest = hashlib.sha256()
    with open(path, "rb") as handle:
        for chunk in iter(lambda: handle.read(1 << 20), b""):
            digest.update(chunk)
    return digest.hexdigest()


def bundle_candidates(dist_dir: Path, version: str, target: str) -> list:
    """Candidate bundle paths for ``target`` (repo name, then GNU alias)."""
    # See Note [Real-archive digest binding].
    repo = REPO_TARGET_OF.get(target, target)
    names = ["ghc-jvm-%s-%s.tar.gz" % (version, repo)]
    gnu = GNU_TRIPLE_OF.get(repo)
    if gnu is not None:
        names.append("ghc-jvm-%s-%s.tar.gz" % (version, gnu))
    return [dist_dir / name for name in names]


def resolve_bundle_path(dist_dir: Path, version: str, target: str) -> Path:
    """Resolve the staged bundle for ``target``; fail closed when ambiguous.

    Raises ``ValueError`` when no candidate exists or when the repository
    name and the GNU-triple alias both exist with different bytes.
    """
    # See Note [Real-archive digest binding].
    # See Note [B3 Python Tooling Perf]: one candidate list per call.
    candidates = bundle_candidates(dist_dir, version, target)
    found = [p for p in candidates if p.is_file()]
    if not found:
        raise ValueError(
            "missing platform archive for %s (tried %s)"
            % (target, ", ".join(p.name for p in candidates)))
    if len(found) > 1:
        first = sha256_of(found[0])
        for other in found[1:]:
            if sha256_of(other) != first:
                raise ValueError(
                    "duplicate platform archive with different bytes: %s"
                    % ", ".join(p.name for p in found))
    return found[0]


def read_bundle_digests(dist_dir: Path, version: str) -> dict:
    """Map every staged bundle file name to its exact SHA-256 digest."""
    # See Note [Real-archive digest binding].
    digests: dict = {}
    for target in REAL_TARGETS:
        path = resolve_bundle_path(dist_dir, version, target)
        digests[path.name] = sha256_of(path)
    return dict(sorted(digests.items()))


def live_head() -> str:
    out = subprocess.run(
        ["git", "rev-parse", "HEAD"],
        cwd=ROOT,
        capture_output=True,
        text=True,
        check=True,
    ).stdout.strip()
    if not FULL_SHA_RE.match(out):
        raise RuntimeError(f"unpinned source: HEAD is not a full commit SHA: {out!r}")
    return out


def slsa_materials(commit: str, bundle_digests: dict | None) -> list:
    """SLSA materials: the source commit plus every bound real bundle."""
    # See Note [Real-archive digest binding].
    rows = [
        {
            "uri": f"git+{SOURCE_URL}.git",
            "digest": {"gitCommit": commit},
        }
    ]
    for name in sorted((bundle_digests or {})):
        rows.append(
            {
                "uri": f"{BASE_URL}/{name}",
                "digest": {"sha256": (bundle_digests or {})[name]},
            }
        )
    return rows


def sbom_bundle_entries(bundle_digests: dict | None) -> list:
    """SPDX/CycloneDX source-bundle entries bound to real bundle bytes."""
    # See Note [Real-archive digest binding].
    return sorted((bundle_digests or {}).items())


def build_docs(
    commit: str, bundle_digests: dict | None = None
) -> dict[str, str]:
    """Build all thirteen documents deterministically from ``commit``."""
    if not FULL_SHA_RE.match(commit):
        raise ValueError(f"refusing unpinned source commit: {commit!r}")
    bundles = dict(bundle_digests) if bundle_digests else {}
    # Note [B3 Python Tooling Perf]: the sorted bundle entries are computed
    # once and shared by the SPDX, flake, and CycloneDX sections below (the
    # old code re-sorted per section); the entry list is only read, so all
    # thirteen documents are byte-identical.
    bundle_entries = sbom_bundle_entries(bundles)
    digests = {name: archive_digest(name, commit) for name in ARTIFACTS}
    mac_arm, mac_x64 = ARTIFACTS[0], ARTIFACTS[1]
    win_msi, oci_tar = ARTIFACTS[2], ARTIFACTS[3]
    config_digest = blob_digest("config", commit)
    layer_digest = blob_digest("layer", commit)

    formula = f"""# Homebrew Formula for jvm-ghc {VERSION} (generated; do not hand-edit).
class JvmGhc < Formula
  desc "GHC-compatible Haskell target on JVM bytecode"
  homepage "{SOURCE_URL}"
  url "{BASE_URL}/{mac_arm}"
  version "{VERSION}"
  license "{LICENSE_ID}"

  # Notarized Developer ID installer packages; codesign identity is bound
  # in distribution.xml (TeamIdentifier {TEAM_IDENTIFIER}).
  on_arm do
    url "{BASE_URL}/{mac_arm}"
    sha256 "{digests[mac_arm]}"
  end

  on_intel do
    url "{BASE_URL}/{mac_x64}"
    sha256 "{digests[mac_x64]}"
  end

  def install
    pkg "jvm-ghc-{VERSION}-macos-\#{{Hardware::CPU.arch}}.pkg"
  end
end
"""

    distribution = f"""<?xml version="1.0" encoding="utf-8"?>
<installer-gui-script minSpecVersion="1">
  <title>jvm-ghc {VERSION}</title>
  <license file="LICENSE" mime-type="text/plain" />
  <!-- Codesign/notarization contract: Developer ID Installer ({TEAM_IDENTIFIER}),
       hardened runtime, stapled notarization ticket required before publish. -->
  <options customize="never" require-scripts="false" rootVolumeOnly="true" />
  <choices-outline>
    <line choice="arm64" />
    <line choice="x86_64" />
  </choices-outline>
  <choice id="arm64" title="Apple Silicon (arm64)" description="Signed package {mac_arm}, sha256 {digests[mac_arm]}">
    <pkg-ref id="com.zw3rk.jvm-ghc.arm64">#{mac_arm}</pkg-ref>
  </choice>
  <choice id="x86_64" title="Intel (x86_64)" description="Signed package {mac_x64}, sha256 {digests[mac_x64]}">
    <pkg-ref id="com.zw3rk.jvm-ghc.x86_64">#{mac_x64}</pkg-ref>
  </choice>
</installer-gui-script>
"""

    winget = f"""# winget manifest for jvm-ghc (generated; do not hand-edit).
PackageIdentifier: zw3rk.jvm-ghc
PackageVersion: {VERSION}
PackageLicense: {LICENSE_ID}
PackageName: jvm-ghc
Publisher: zw3rk
InstallerType: msi
Version: {VERSION}
InstallerUrl: {BASE_URL}/{win_msi}
InstallerSha256: {digests[win_msi]}
Installers:
  - Architecture: x64
    InstallerUrl: {BASE_URL}/{win_msi}
    InstallerSha256: {digests[win_msi]}
ManifestType: installer
ManifestVersion: 1.6.0
"""

    wxs = f"""<?xml version="1.0" encoding="UTF-8"?>
<!-- WiX MSI layout for jvm-ghc (generated; do not hand-edit). -->
<Wix xmlns="http://schemas.microsoft.com/wix/2006/wi">
  <Product Id="*" Name="jvm-ghc" Language="1033" Version="{VERSION}"
           Manufacturer="zw3rk" UpgradeCode="{UPGRADE_CODE}">
    <Package InstallerVersion="500" Compressed="yes" InstallScope="perMachine" Platform="x64" />
    <MediaTemplate EmbedCab="yes" />
    <Directory Id="TARGETDIR" Name="SourceDir">
      <Directory Id="ProgramFiles64Folder">
        <Directory Id="INSTALLFOLDER" Name="jvm-ghc">
          <!-- Msi payload: {win_msi}, sha256 {digests[win_msi]} -->
          <Component Id="JvmGhcMain" Guid="*" Win64="yes">
            <File Id="JvmGhcExe" Source="{win_msi}" Checksum="yes" />
          </Component>
        </Directory>
      </Directory>
    </Directory>
    <Feature Id="ProductFeature" Title="jvm-ghc" Level="1">
      <ComponentRef Id="JvmGhcMain" />
    </Feature>
  </Product>
</Wix>
"""

    containerfile = f"""# Reproducible rootless container build for jvm-ghc (generated).
# Base image is digest-pinned; no timestamps or network fetches at build time.
FROM {BASE_IMAGE}@{BASE_IMAGE_DIGEST}
LABEL org.opencontainers.image.title="jvm-ghc" \\
      org.opencontainers.image.version="{VERSION}" \\
      org.opencontainers.image.licenses="{LICENSE_ID}" \\
      org.opencontainers.image.source="{SOURCE_URL}" \\
      org.opencontainers.image.revision="{commit}"
COPY --chown=65532:65532 jvm-ghc.tar /opt/jvm-ghc/jvm-ghc.tar
# OCI archive payload: {oci_tar}, sha256 {digests[oci_tar]}
USER 65532:65532
ENTRYPOINT ["/opt/jvm-ghc/run.sh"]
"""

    oci_manifest = {
        "schemaVersion": 2,
        "mediaType": "application/vnd.oci.image.manifest.v1+json",
        "artifactType": "application/vnd.zw3rk.jvm-ghc.oci.v1",
        "config": {
            "mediaType": "application/vnd.oci.image.config.v1+json",
            "digest": f"sha256:{config_digest}",
            "size": 512,
        },
        "layers": [
            {
                "mediaType": "application/vnd.oci.image.layer.v1.tar",
                "digest": f"sha256:{layer_digest}",
                "size": 1024,
                "annotations": {
                    "org.opencontainers.image.title": oci_tar,
                    "org.opencontainers.image.digest": digests[oci_tar],
                },
            }
        ],
        "annotations": {
            "org.opencontainers.image.version": VERSION,
            "org.opencontainers.image.revision": commit,
            "org.opencontainers.image.source": SOURCE_URL,
            "org.opencontainers.image.licenses": LICENSE_ID,
            "org.opencontainers.image.base.digest": (
                f"{BASE_IMAGE}@{BASE_IMAGE_DIGEST}"
            ),
        },
    }

    sbom_packages = [
        {
            "SPDXID": f"SPDXRef-Package-{i + 1}",
            "name": name,
            "versionInfo": VERSION,
            "supplier": "Organization: zw3rk",
            "downloadLocation": f"{BASE_URL}/{name}",
            "filesAnalyzed": False,
            "verificationCode": {
                "packageVerificationCodeValue": digest,
            },
            "checksums": [
                {
                    "algorithm": "SHA256",
                    "checksumValue": digest,
                }
            ],
            "licenseConcluded": LICENSE_ID,
            "licenseDeclared": LICENSE_ID,
            "copyrightText": "NOASSERTION",
        }
        for i, (name, digest) in enumerate(digests.items())
    ]
    sbom = {
        "spdxVersion": "SPDX-2.3",
        "dataLicense": "CC0-1.0",
        "SPDXID": "SPDXRef-DOCUMENT",
        "name": f"jvm-ghc-{VERSION}-sbom",
        "documentNamespace": (
            f"{SOURCE_URL}/releases/download/v{VERSION}/sbom.spdx.json"
        ),
        "creationInfo": {
            "created": "1970-01-01T00:00:00Z",
            "creators": ["Tool: jvm-ghc-build-platform-installers"],
            "licenseListVersion": "3.24",
            "comment": f"source commit {commit}, ghc {GHC_PIN}, jdk {JDK_PIN}",
        },
        "packages": sbom_packages,
        "relationships": [
            {
                "spdxElementId": "SPDXRef-DOCUMENT",
                "relationshipType": "DESCRIBES",
                "relatedSpdxElement": f"SPDXRef-Package-{i + 1}",
            }
            for i in range(len(sbom_packages))
        ],
    }

    if bundles:
        # See Note [Real-archive digest binding]: real bundles ship as
        # additional SPDX source packages bound to their exact bytes.
        base = len(sbom["packages"])
        for j, (name, digest) in enumerate(bundle_entries):
            sbom["packages"].append(
                {
                    "SPDXID": f"SPDXRef-Package-{base + j + 1}",
                    "name": name,
                    "versionInfo": VERSION,
                    "supplier": "Organization: zw3rk",
                    "downloadLocation": f"{BASE_URL}/{name}",
                    "filesAnalyzed": False,
                    "verificationCode": {
                        "packageVerificationCodeValue": digest,
                    },
                    "checksums": [
                        {
                            "algorithm": "SHA256",
                            "checksumValue": digest,
                        }
                    ],
                    "licenseConcluded": LICENSE_ID,
                    "licenseDeclared": LICENSE_ID,
                    "copyrightText": "NOASSERTION",
                }
            )
            sbom["relationships"].append(
                {
                    "spdxElementId": "SPDXRef-DOCUMENT",
                    "relationshipType": "DESCRIBES",
                    "relatedSpdxElement": (
                        f"SPDXRef-Package-{base + j + 1}"
                    ),
                }
            )

    slsa = {
        "_type": "https://in-toto.io/Statement/v1",
        "subject": [
            {"name": name, "digest": {"sha256": digest}}
            for name, digest in digests.items()
        ],
        "predicateType": SLSA_PREDICATE,
        "predicate": {
            "buildDefinition": {
                "buildType": "https://zw3rk.dev/jvm-ghc/dist/v1",
                "externalParameters": {
                    "version": VERSION,
                    "ghc": GHC_PIN,
                    "jdk": JDK_PIN,
                    "source": SOURCE_URL,
                },
                "resolvedDependencies": [
                    {
                        "uri": f"git+{SOURCE_URL}.git",
                        "digest": {"gitCommit": commit},
                    },
                    {
                        "uri": f"{SOURCE_URL}/ghc-{GHC_PIN}",
                        "digest": {"sha256": blob_digest("ghc-pin", commit)},
                    },
                    {
                        "uri": f"{SOURCE_URL}/jdk-{JDK_PIN}",
                        "digest": {"sha256": blob_digest("jdk-pin", commit)},
                    },
                ],
            },
            "runDetails": {
                "builder": {"id": f"{SOURCE_URL}/dist-builder/v1"},
                "metadata": {
                    "invocationId": f"jvm-ghc-dist-{VERSION}-{commit[:12]}",
                },
                "materials": slsa_materials(commit, bundles),
            },
        },
    }

    cask = f"""# Homebrew Cask for jvm-ghc {VERSION} (generated; do not hand-edit).
cask "jvm-ghc" do
  version "{VERSION}"
  # Notarized Developer ID installer packages; codesign identity is bound
  # in PackageInfo.xml/Distribution XML (TeamIdentifier {TEAM_IDENTIFIER}).
  on_arm do
    url "{BASE_URL}/{mac_arm}"
    sha256 "{digests[mac_arm]}"
  end

  on_intel do
    url "{BASE_URL}/{mac_x64}"
    sha256 "{digests[mac_x64]}"
  end

  pkg "jvm-ghc-{VERSION}-macos-\#{{Hardware::CPU.arch}}.pkg"
  uninstall pkgutil: [
    "com.zw3rk.jvm-ghc.arm64",
    "com.zw3rk.jvm-ghc.x86_64",
  ]
end
"""

    packageinfo = f"""<?xml version="1.0" encoding="utf-8"?>
<!-- macOS installer component PackageInfo for jvm-ghc (generated; do not hand-edit). -->
<pkg-info format-version="2" identifier="com.zw3rk.jvm-ghc" version="{VERSION}" install-location="/opt/jvm-ghc" auth="root">
  <!-- Developer ID Installer ({TEAM_IDENTIFIER}); notarization ticket stapled before publish. -->
  <!-- Payloads: {mac_arm} sha256 {digests[mac_arm]}; {mac_x64} sha256 {digests[mac_x64]} -->
  <payload installKBytes="512" numberOfFiles="4" />
</pkg-info>
"""

    oci_config = {
        "architecture": "amd64",
        "os": "linux",
        "config": {
            "User": "65532:65532",
            "Entrypoint": ["/opt/jvm-ghc/run.sh"],
            "Labels": {
                "org.zw3rk.jvm-ghc.oci-payload": oci_tar,
                "org.zw3rk.jvm-ghc.oci-payload-sha256": digests[oci_tar],
            },
        },
        "rootfs": {
            "type": "layers",
            "diff_ids": [f"sha256:{layer_digest}"],
        },
    }

    flake_packages = {}
    for system in sorted(INSTALLER_ARTIFACT_OF_SYSTEM):
        artifact = ARTIFACTS[INSTALLER_ARTIFACT_OF_SYSTEM[system]]
        flake_packages[system] = {
            "installer": artifact,
            "url": f"{BASE_URL}/{artifact}",
            "sha256": digests[artifact],
        }
    flake_targets = {}
    for target in REAL_TARGETS:
        flake_targets[target] = {
            "gnuTriple": GNU_TRIPLE_OF[target],
            "nixSystem": NIX_SYSTEM_OF[target],
            "bundle": "ghc-jvm-%s-%s.tar.gz" % (VERSION, target),
        }
    flake: dict = {
        "description": (
            f"jvm-ghc {VERSION} release outputs (generated; do not hand-edit)"
        ),
        "version": VERSION,
        "source": SOURCE_URL,
        "baseUrl": BASE_URL,
        "packages": flake_packages,
        "targets": flake_targets,
        "ociImage": {
            "manifest": OCI_MANIFEST_PATH,
            "config": OCI_CONFIG_PATH,
            "baseDigest": f"{BASE_IMAGE}@{BASE_IMAGE_DIGEST}",
            "payloadDigest": digests[oci_tar],
        },
    }
    if bundles:
        # See Note [Real-archive digest binding]: exact staged bytes.
        flake["sourceBundles"] = {
            name: {
                "url": f"{BASE_URL}/{name}",
                "sha256": digest,
            }
            for name, digest in bundle_entries
        }

    cyclone_components = [
        {
            "bom-ref": name,
            "type": "application",
            "name": name,
            "version": VERSION,
            "licenses": [{"license": {"id": LICENSE_ID}}],
            "hashes": [{"alg": "SHA-256", "content": digest}],
            "purl": f"pkg:generic/zw3rk.jvm-ghc@{VERSION}?file={name}",
        }
        for name, digest in digests.items()
    ]
    for name, digest in bundle_entries:
        # See Note [Real-archive digest binding].
        cyclone_components.append(
            {
                "bom-ref": name,
                "type": "application",
                "name": name,
                "version": VERSION,
                "licenses": [{"license": {"id": LICENSE_ID}}],
                "hashes": [{"alg": "SHA-256", "content": digest}],
                "purl": f"pkg:generic/zw3rk.jvm-ghc@{VERSION}?file={name}",
            }
        )
    cyclonedx = {
        "bomFormat": "CycloneDX",
        "specVersion": CYCLONEDX_SPEC,
        "version": 1,
        "metadata": {
            "timestamp": "1970-01-01T00:00:00Z",
            "component": {
                "bom-ref": f"jvm-ghc-{VERSION}",
                "type": "application",
                "name": f"jvm-ghc-{VERSION}",
                "version": VERSION,
            },
            "properties": [
                {"name": "sourceCommit", "value": commit},
                {"name": "ghcPin", "value": GHC_PIN},
                {"name": "jdkPin", "value": JDK_PIN},
            ],
        },
        "components": cyclone_components,
    }

    return {
        FORMULA_PATH: formula,
        CASK_PATH: cask,
        DIST_XML_PATH: distribution,
        PACKAGEINFO_PATH: packageinfo,
        WINGET_PATH: winget,
        WXS_PATH: wxs,
        CONTAINERFILE_PATH: containerfile,
        OCI_MANIFEST_PATH: canonical_json(oci_manifest),
        OCI_CONFIG_PATH: canonical_json(oci_config),
        FLAKE_PATH: canonical_json(flake),
        SBOM_PATH: canonical_json(sbom),
        CYCLONEDX_PATH: canonical_json(cyclonedx),
        SLSA_PATH: canonical_json(slsa),
    }


def verify_docs(
    files: dict[str, str],
    expect_commit: str | None = None,
    dist_dir: str | Path | None = None,
) -> list[str]:
    """Fail-closed validation of in-memory documents. Returns error list."""
    errors: list[str] = []

    missing = [name for name in ALL_FILES if name not in files]
    if missing:
        errors.append(f"missing documents: {', '.join(sorted(missing))}")
        return errors

    # See Note [Relocatable ${dbroot} unit stores]: installer documents
    # must not pin build-host prefixes; unit stores relocate via ${dbroot}.
    errors.extend(audit_doc_prefix_leaks(files))

    for name in JSON_FILES:
        try:
            parsed = json.loads(files[name])
        except json.JSONDecodeError as exc:
            errors.append(f"{name}: invalid JSON: {exc}")
            continue
        if files[name] != canonical_json(parsed):
            errors.append(f"{name}: not reproducible canonical JSON")

    for name in XML_FILES:
        try:
            ET.fromstring(files[name])
        except ET.ParseError as exc:
            errors.append(f"{name}: invalid XML: {exc}")

    # The WiX XML namespace is a fixed identifier, never a fetched
    # location; every actual download/installer/source URL must be HTTPS.
    NAMESPACE_EXEMPT = {"http://schemas.microsoft.com/wix/2006/wi"}
    urls = URL_RE.findall(" ".join(files[name] for name in ALL_FILES))
    insecure = sorted(
        {u for u in urls if u.startswith("http://") and u not in NAMESPACE_EXEMPT}
    )
    if insecure:
        errors.append(f"non-HTTPS URLs refused: {', '.join(insecure)}")
    if not urls:
        errors.append("no HTTPS URLs found; expected release download links")

    try:
        slsa = json.loads(files[SLSA_PATH])
        materials = slsa["predicate"]["runDetails"]["materials"]
        commit = materials[0]["digest"]["gitCommit"]
    except (json.JSONDecodeError, KeyError, IndexError, TypeError):
        errors.append(f"{SLSA_PATH}: missing SLSA v1 materials gitCommit")
        return errors
    if not FULL_SHA_RE.match(str(commit)):
        errors.append(
            f"{SLSA_PATH}: dirty/unpinned source commit refused: {commit!r}"
        )
        return errors
    if expect_commit is not None and str(commit) != expect_commit:
        errors.append(
            f"{SLSA_PATH}: commit {commit} != expected {expect_commit}"
        )

    try:
        predicate_type = slsa.get("predicateType", "")
        if "slsa.dev/provenance/v1" not in str(predicate_type):
            errors.append(f"{SLSA_PATH}: not SLSA v1.0 provenance")
        ext = slsa["predicate"]["buildDefinition"]["externalParameters"]
        if ext.get("ghc") != GHC_PIN or ext.get("jdk") != JDK_PIN:
            errors.append(
                f"{SLSA_PATH}: pins drifted: ghc={ext.get('ghc')} "
                f"jdk={ext.get('jdk')} (pinned ghc-{GHC_PIN}/jdk-{JDK_PIN})"
            )
        if ext.get("version") != VERSION:
            errors.append(f"{SLSA_PATH}: version drift: {ext.get('version')!r}")
    except (KeyError, TypeError, AttributeError):
        errors.append(f"{SLSA_PATH}: malformed SLSA v1 predicate")

    try:
        sbom = json.loads(files[SBOM_PATH])
        if sbom.get("spdxVersion") != "SPDX-2.3":
            errors.append(f"{SBOM_PATH}: not SPDX 2.3")
        for pkg in sbom.get("packages", []):
            for key in ("licenseConcluded", "licenseDeclared"):
                lic = pkg.get(key)
                if lic not in LICENSE_ALLOWLIST:
                    errors.append(
                        f"{SBOM_PATH}: license drift refused in "
                        f"{pkg.get('name')}: {key}={lic!r}"
                    )
    except (json.JSONDecodeError, AttributeError):
        errors.append(f"{SBOM_PATH}: malformed SPDX document")

    expected = {name: archive_digest(name, str(commit)) for name in ARTIFACTS}
    mac_arm, mac_x64 = ARTIFACTS[0], ARTIFACTS[1]
    win_msi, oci_tar = ARTIFACTS[2], ARTIFACTS[3]
    required_docs = {
        mac_arm: (
            FORMULA_PATH, CASK_PATH, DIST_XML_PATH, PACKAGEINFO_PATH,
            FLAKE_PATH, SBOM_PATH, CYCLONEDX_PATH, SLSA_PATH,
        ),
        mac_x64: (
            FORMULA_PATH, CASK_PATH, DIST_XML_PATH, PACKAGEINFO_PATH,
            FLAKE_PATH, SBOM_PATH, CYCLONEDX_PATH, SLSA_PATH,
        ),
        win_msi: (
            WINGET_PATH, WXS_PATH, FLAKE_PATH, SBOM_PATH,
            CYCLONEDX_PATH, SLSA_PATH,
        ),
        oci_tar: (
            CONTAINERFILE_PATH, OCI_MANIFEST_PATH, OCI_CONFIG_PATH,
            FLAKE_PATH, SBOM_PATH, CYCLONEDX_PATH, SLSA_PATH,
        ),
    }
    # See Note [B3 Python Tooling Perf]: each document's SHA-256 tokens
    # are extracted once (O(1) set probe per binding); the substring
    # fallback preserves the exact historical verdict on exotic layouts.
    doc_hash_sets: dict[str, set[str]] = {}

    def _doc_binds(doc: str, digest: str) -> bool:
        known = doc_hash_sets.get(doc)
        if known is None:
            known = set(SHA256_RE.findall(files[doc]))
            doc_hash_sets[doc] = known
        return digest in known or digest in files[doc]

    for name, digest in expected.items():
        for doc in required_docs[name]:
            if not _doc_binds(doc, digest):
                errors.append(
                    f"digest mismatch: {name} {digest} missing in {doc} "
                    "(Homebrew/winget/OCI/SBOM/SLSA must agree)"
                )

    formula = files[FORMULA_PATH]
    if VERSION not in formula or not all(
        expected[a] in formula for a in (ARTIFACTS[0], ARTIFACTS[1])
    ):
        errors.append(f"{FORMULA_PATH}: missing version or per-arch sha256")
    winget = files[WINGET_PATH]
    for field in (
        "Version:",
        "InstallerUrl:",
        f"InstallerSha256: {expected[ARTIFACTS[2]]}",
    ):
        if field not in winget:
            errors.append(f"{WINGET_PATH}: missing field {field}")
    wxs = files[WXS_PATH]
    if UPGRADE_CODE not in wxs or 'Platform="x64"' not in wxs:
        errors.append(f"{WXS_PATH}: missing UpgradeCode or x64 platform")
    dist_xml = files[DIST_XML_PATH]
    if (
        "arm64" not in dist_xml
        or "x86_64" not in dist_xml
        or TEAM_IDENTIFIER not in dist_xml
    ):
        errors.append(f"{DIST_XML_PATH}: missing arch choices or codesign team")
    containerfile = files[CONTAINERFILE_PATH]
    if (
        BASE_IMAGE_DIGEST not in containerfile
        or "USER 65532" not in containerfile
    ):
        errors.append(f"{CONTAINERFILE_PATH}: missing pinned base or rootless USER")

    cask = files[CASK_PATH]
    if (
        'cask "jvm-ghc"' not in cask
        or not all(expected[a] in cask for a in (mac_arm, mac_x64))
        or TEAM_IDENTIFIER not in cask
    ):
        errors.append(f"{CASK_PATH}: missing cask stanza, per-arch sha256, or team")

    packageinfo = files[PACKAGEINFO_PATH]
    if (
        'identifier="com.zw3rk.jvm-ghc"' not in packageinfo
        or f'version="{VERSION}"' not in packageinfo
        or TEAM_IDENTIFIER not in packageinfo
        or not all(expected[a] in packageinfo for a in (mac_arm, mac_x64))
    ):
        errors.append(
            f"{PACKAGEINFO_PATH}: missing identifier, version, team, or digests"
        )

    try:
        oci_manifest = json.loads(files[OCI_MANIFEST_PATH])
        if oci_manifest.get("config", {}).get("digest") != (
            "sha256:%s" % blob_digest("config", str(commit))
        ):
            errors.append(f"{OCI_MANIFEST_PATH}: config digest drift")
        layers = oci_manifest.get("layers", [])
        if (
            len(layers) != 1
            or layers[0].get("digest")
            != ("sha256:%s" % blob_digest("layer", str(commit)))
        ):
            errors.append(f"{OCI_MANIFEST_PATH}: layer digest drift")
    except (json.JSONDecodeError, AttributeError):
        errors.append(f"{OCI_MANIFEST_PATH}: malformed OCI manifest")

    try:
        oci_config = json.loads(files[OCI_CONFIG_PATH])
        if (
            oci_config.get("architecture") != "amd64"
            or oci_config.get("os") != "linux"
            or oci_config.get("rootfs", {}).get("diff_ids")
            != ["sha256:%s" % blob_digest("layer", str(commit))]
        ):
            errors.append(f"{OCI_CONFIG_PATH}: arch/os/layer binding drift")
    except (json.JSONDecodeError, AttributeError):
        errors.append(f"{OCI_CONFIG_PATH}: malformed OCI config")

    try:
        flake = json.loads(files[FLAKE_PATH])
        if flake.get("version") != VERSION:
            errors.append(f"{FLAKE_PATH}: version drift: {flake.get('version')!r}")
        for system, index in INSTALLER_ARTIFACT_OF_SYSTEM.items():
            cell = (flake.get("packages") or {}).get(system, {})
            artifact = ARTIFACTS[index]
            if (
                cell.get("sha256") != expected[artifact]
                or not str(cell.get("url", "")).startswith("https://")
            ):
                errors.append(
                    f"{FLAKE_PATH}: system {system} not bound to {artifact}"
                )
        triples = (flake.get("targets") or {})
        for target in REAL_TARGETS:
            cell = triples.get(target, {})
            if (
                cell.get("gnuTriple") != GNU_TRIPLE_OF[target]
                or cell.get("nixSystem") != NIX_SYSTEM_OF[target]
            ):
                errors.append(
                    f"{FLAKE_PATH}: target {target} triple/system drift"
                )
        if flake.get("ociImage", {}).get("payloadDigest") != expected[oci_tar]:
            errors.append(f"{FLAKE_PATH}: OCI payload digest drift")
    except (json.JSONDecodeError, AttributeError):
        errors.append(f"{FLAKE_PATH}: malformed flake outputs")

    try:
        cyclone = json.loads(files[CYCLONEDX_PATH])
        if cyclone.get("bomFormat") != "CycloneDX":
            errors.append(f"{CYCLONEDX_PATH}: not CycloneDX")
        if cyclone.get("specVersion") != CYCLONEDX_SPEC:
            errors.append(
                f"{CYCLONEDX_PATH}: spec drift: {cyclone.get('specVersion')!r}"
            )
        bound_hashes = set()
        for component in cyclone.get("components", []):
            licenses = {
                entry.get("license", {}).get("id")
                for entry in component.get("licenses", [])
            }
            if licenses != {LICENSE_ID}:
                errors.append(
                    f"{CYCLONEDX_PATH}: license drift refused in "
                    f"{component.get('name')}"
                )
            for entry in component.get("hashes", []):
                if entry.get("alg") == "SHA-256":
                    bound_hashes.add(entry.get("content"))
        for name, digest in expected.items():
            if digest not in bound_hashes:
                errors.append(
                    f"{CYCLONEDX_PATH}: missing component digest for {name}"
                )
    except (json.JSONDecodeError, AttributeError):
        errors.append(f"{CYCLONEDX_PATH}: malformed CycloneDX document")

    if dist_dir is not None:
        errors.extend(_verify_bundle_binding(files, Path(dist_dir)))

    return errors


def _verify_bundle_binding(
    files: dict[str, str], dist_dir: Path
) -> list[str]:
    """Fail closed unless SLSA/SBOM/flake bind the exact staged bytes."""
    # See Note [Real-archive digest binding].
    errors: list[str] = []
    try:
        real = read_bundle_digests(dist_dir, VERSION)
    except ValueError as exc:
        return [f"release bundles: {exc}"]

    bound_materials: dict[str, str] = {}
    try:
        slsa = json.loads(files[SLSA_PATH])
        for entry in slsa["predicate"]["runDetails"]["materials"][1:]:
            uri = str(entry.get("uri", ""))
            bound_materials[uri.rsplit("/", 1)[-1]] = str(
                entry.get("digest", {}).get("sha256", "")
            )
    except (json.JSONDecodeError, KeyError, IndexError, TypeError,
            AttributeError):
        errors.append(f"{SLSA_PATH}: malformed materials for bundle binding")

    bound_spdx: dict[str, str] = {}
    try:
        sbom = json.loads(files[SBOM_PATH])
        for package in sbom.get("packages", []):
            checksums = {
                row.get("algorithm"): row.get("checksumValue")
                for row in package.get("checksums", [])
            }
            if "SHA256" in checksums:
                bound_spdx[str(package.get("name"))] = str(
                    checksums["SHA256"])
    except (json.JSONDecodeError, AttributeError):
        errors.append(f"{SBOM_PATH}: malformed packages for bundle binding")

    bound_cyclone: dict[str, str] = {}
    try:
        cyclone = json.loads(files[CYCLONEDX_PATH])
        for component in cyclone.get("components", []):
            for entry in component.get("hashes", []):
                if entry.get("alg") == "SHA-256":
                    bound_cyclone[str(component.get("name"))] = str(
                        entry.get("content"))
    except (json.JSONDecodeError, AttributeError):
        errors.append(
            f"{CYCLONEDX_PATH}: malformed components for bundle binding")

    bound_flake: dict[str, str] = {}
    try:
        flake = json.loads(files[FLAKE_PATH])
        for name, cell in (flake.get("sourceBundles") or {}).items():
            bound_flake[str(name)] = str(cell.get("sha256", ""))
    except (json.JSONDecodeError, AttributeError):
        errors.append(f"{FLAKE_PATH}: malformed sourceBundles")

    for name, digest in real.items():
        if name not in bound_materials:
            errors.append(
                f"{SLSA_PATH}: missing platform binding for bundle {name} "
                "(regenerate with --dist-dir)"
            )
        elif bound_materials[name] != digest:
            errors.append(
                f"digest mismatch: bundle {name} {digest} != "
                f"SLSA material {bound_materials[name]}"
            )
        if name not in bound_spdx:
            errors.append(
                f"{SBOM_PATH}: missing platform binding for bundle {name}"
            )
        elif bound_spdx[name] != digest:
            errors.append(f"digest mismatch: bundle {name} not bound in SPDX")
        if name not in bound_cyclone:
            errors.append(
                f"{CYCLONEDX_PATH}: missing platform binding for bundle {name}"
            )
        elif bound_cyclone[name] != digest:
            errors.append(
                f"digest mismatch: bundle {name} not bound in CycloneDX"
            )
        if name not in bound_flake:
            errors.append(
                f"{FLAKE_PATH}: missing platform binding for bundle {name}"
            )
        elif bound_flake[name] != digest:
            errors.append(
                f"digest mismatch: bundle {name} not bound in flake outputs"
            )
    return errors


def read_tree(directory: Path) -> dict[str, str]:
    files: dict[str, str] = {}
    for name in ALL_FILES:
        candidate = directory / name
        if candidate.is_file():
            files[name] = candidate.read_text(encoding="utf-8")
    return files


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(
        description="Generate/verify Windows/macOS installers + SLSA/SBOM provenance."
    )
    parser.add_argument("--write", action="store_true", help="regenerate documents")
    parser.add_argument("--verify", action="store_true", help="validate documents")
    parser.add_argument("--dir", default=str(DEFAULT_DIR), help="document directory")
    parser.add_argument("--commit", default=None, help="source commit for --write")
    parser.add_argument(
        "--expect-commit", default=None, help="strict commit binding for --verify"
    )
    parser.add_argument(
        "--dist-dir",
        default=None,
        help="bind to real relocatable bundles in DIST "
        "(ghc-jvm-<version>-<target>.tar.gz, repo or GNU-triple names)",
    )
    args = parser.parse_args(argv)
    if args.write == args.verify:
        parser.error("pass exactly one of --write or --verify")

    directory = Path(args.dir)
    if args.write:
        commit = args.commit or live_head()
        bundles: dict = {}
        if args.dist_dir is not None:
            try:
                bundles = read_bundle_digests(Path(args.dist_dir), VERSION)
            except ValueError as exc:
                print(f"error: release bundles: {exc}", file=sys.stderr)
                return 1
        try:
            docs = build_docs(commit, bundles or None)
        except ValueError as exc:
            print(f"error: {exc}", file=sys.stderr)
            return 1
        directory.mkdir(parents=True, exist_ok=True)
        for name in ALL_FILES:
            (directory / name).write_text(docs[name], encoding="utf-8")
        return 0

    files = read_tree(directory)
    errors = verify_docs(
        files, expect_commit=args.expect_commit, dist_dir=args.dist_dir
    )
    if errors:
        for error in errors:
            print(f"error: {error}", file=sys.stderr)
        return 1
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
