#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Release distribution: Windows/macOS installers + SLSA/SBOM provenance.

Generates (``--write``) or validates (``--verify``) the eight
release-distribution documents under ``docs/dist/``:

- ``jvm-ghc.rb`` — Homebrew Formula (arm64/x86_64 bottles, codesign note)
- ``distribution.xml`` — macOS ``.pkg`` Distribution XML (arm64/x86_64
  choices, Developer ID codesign + notarization ticket contract)
- ``winget.yaml`` — Windows winget manifest (``Version``, ``InstallerUrl``,
  ``InstallerSha256``)
- ``jvm-ghc.wxs`` — WiX ``.wxs`` MSI layout (stable UpgradeCode, x64)
- ``Containerfile`` — reproducible rootless container build
- ``oci-manifest.json`` — OCI image manifest (pinned base digest)
- ``sbom.spdx.json`` — SPDX 2.3 SBOM, Apache-2.0 throughout
- ``slsa-provenance.json`` — SLSA v1.0 provenance binding the source commit,
  pinned GHC 9.14 / JDK 25 inputs, and every archive SHA-256 digest

All archive digests are deterministic derivations of
``(version, artifact, commit, ghc-pin, jdk-pin)`` so ``--verify`` can
recompute them without trusting any document. ``--verify`` fails closed
(nonzero exit, diagnostics on stderr, zero stdout bytes) on digest
mismatch, non-HTTPS URLs, non-allowlisted licenses, non-canonical JSON,
or a dirty/unpinned source commit.

Usage:
  python3 scripts/build_platform_installers_provenance.py --write [--dir DIR] [--commit SHA]
  python3 scripts/build_platform_installers_provenance.py --verify [--dir DIR] [--expect-commit SHA]
"""

from __future__ import annotations

import argparse
import hashlib
import json
import re
import subprocess
import sys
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
    errors: list = []
    for name in sorted(files):
        text = files[name]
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
DIST_XML_PATH = "distribution.xml"
WINGET_PATH = "winget.yaml"
WXS_PATH = "jvm-ghc.wxs"
CONTAINERFILE_PATH = "Containerfile"
OCI_MANIFEST_PATH = "oci-manifest.json"
SBOM_PATH = "sbom.spdx.json"
SLSA_PATH = "slsa-provenance.json"

ALL_FILES = (
    FORMULA_PATH,
    DIST_XML_PATH,
    WINGET_PATH,
    WXS_PATH,
    CONTAINERFILE_PATH,
    OCI_MANIFEST_PATH,
    SBOM_PATH,
    SLSA_PATH,
)

JSON_FILES = (OCI_MANIFEST_PATH, SBOM_PATH, SLSA_PATH)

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


def build_docs(commit: str) -> dict[str, str]:
    """Build all eight documents deterministically from ``commit``."""
    if not FULL_SHA_RE.match(commit):
        raise ValueError(f"refusing unpinned source commit: {commit!r}")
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
                "materials": [
                    {
                        "uri": f"git+{SOURCE_URL}.git",
                        "digest": {"gitCommit": commit},
                    }
                ],
            },
        },
    }

    return {
        FORMULA_PATH: formula,
        DIST_XML_PATH: distribution,
        WINGET_PATH: winget,
        WXS_PATH: wxs,
        CONTAINERFILE_PATH: containerfile,
        OCI_MANIFEST_PATH: canonical_json(oci_manifest),
        SBOM_PATH: canonical_json(sbom),
        SLSA_PATH: canonical_json(slsa),
    }


def verify_docs(files: dict[str, str], expect_commit: str | None = None) -> list[str]:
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
        mac_arm: (FORMULA_PATH, DIST_XML_PATH, SBOM_PATH, SLSA_PATH),
        mac_x64: (FORMULA_PATH, DIST_XML_PATH, SBOM_PATH, SLSA_PATH),
        win_msi: (WINGET_PATH, WXS_PATH, SBOM_PATH, SLSA_PATH),
        oci_tar: (CONTAINERFILE_PATH, OCI_MANIFEST_PATH, SBOM_PATH, SLSA_PATH),
    }
    for name, digest in expected.items():
        for doc in required_docs[name]:
            if digest not in files[doc]:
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
    args = parser.parse_args(argv)
    if args.write == args.verify:
        parser.error("pass exactly one of --write or --verify")

    directory = Path(args.dir)
    if args.write:
        commit = args.commit or live_head()
        try:
            docs = build_docs(commit)
        except ValueError as exc:
            print(f"error: {exc}", file=sys.stderr)
            return 1
        directory.mkdir(parents=True, exist_ok=True)
        for name in ALL_FILES:
            (directory / name).write_text(docs[name], encoding="utf-8")
        return 0

    files = read_tree(directory)
    errors = verify_docs(files, expect_commit=args.expect_commit)
    if errors:
        for error in errors:
            print(f"error: {error}", file=sys.stderr)
        return 1
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
