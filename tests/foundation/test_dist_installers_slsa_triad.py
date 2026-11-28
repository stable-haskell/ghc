#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Slot 12: Windows/macOS installers + SLSA/SBOM provenance triad.

Covers ``scripts/build_platform_installers_provenance.py`` wired end to
end against real ``scripts/build_relocatable_archive.py`` bundles
(``x86_64-w64-mingw32``, ``aarch64-apple-darwin``, ``x86_64-linux-gnu``,
``aarch64-linux-gnu``):

* regression: ``--write --dist-dir`` is byte-identical across runs for a
  fixed commit, ``--verify --dist-dir`` accepts the fresh set with zero
  stdout bytes, and every SLSA material / SPDX / CycloneDX / Nix binding
  recomputes exactly from the staged bundle bytes.
* positive (+): all thirteen documents are present with their required
  fields (WiX ``.wxs``/winget, Homebrew formula/Cask, ``.pkg``
  ``Distribution``/``PackageInfo`` XML, OCI manifest/config, Nix flake
  outputs, SPDX/CycloneDX SBOM, SLSA v1.0 provenance); installer digests
  are cross-linked across every consumer; licenses are Apache-2.0 only;
  pins are GHC 9.14 / JDK 25; JSON is canonical and XML is well-formed.
* negative (-): fail-closed refusal (nonzero exit, zero stdout bytes) on
  a tampered bundle byte, a missing platform archive, a tampered
  installer digest, an ``http://`` URL, GPL license drift (SPDX and
  CycloneDX), a dirty/unpinned source commit, malformed ``Distribution``
  XML, truncated CycloneDX JSON, and unbound synthetic documents
  presented with ``--dist-dir``.
"""

from __future__ import annotations

import hashlib
import json
import re
import shutil
import subprocess
import sys
import tempfile
import unittest
import xml.etree.ElementTree as ET
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
BUILDER = ROOT / "scripts" / "build_relocatable_archive.py"
SCRIPT = ROOT / "scripts" / "build_platform_installers_provenance.py"

VERSION = "0.1.0"
# Repository target -> GNU-triple alias exercised by the alias probe.
GNU_TRIPLES = {
    "darwin-arm64": "aarch64-apple-darwin",
    "linux-x86_64": "x86_64-linux-gnu",
    "linux-arm64": "aarch64-linux-gnu",
    "windows-x86_64": "x86_64-w64-mingw32",
}
TARGETS = tuple(GNU_TRIPLES)

ALL_FILES = (
    "jvm-ghc.rb",
    "jvm-ghc-cask.rb",
    "distribution.xml",
    "PackageInfo.xml",
    "winget.yaml",
    "jvm-ghc.wxs",
    "Containerfile",
    "oci-manifest.json",
    "oci-config.json",
    "flake-outputs.json",
    "sbom.spdx.json",
    "sbom.cyclonedx.json",
    "slsa-provenance.json",
)

FIXED_COMMIT = "a" * 38 + "19"

_SHARED_TMP = None
_SHARED_DIST = None
_SHARED_DOCS = None


def _load_provenance():
    import importlib.util

    spec = importlib.util.spec_from_file_location(
        "build_platform_installers_provenance", SCRIPT)
    mod = importlib.util.module_from_spec(spec)
    sys.modules["build_platform_installers_provenance"] = mod
    spec.loader.exec_module(mod)
    return mod


def _run_builder(*args: str) -> subprocess.CompletedProcess:
    return subprocess.run(
        [sys.executable, str(BUILDER), *args],
        cwd=str(ROOT), capture_output=True, text=True, timeout=300,
    )


def _run_script(*args: str) -> subprocess.CompletedProcess:
    return subprocess.run(
        [sys.executable, str(SCRIPT), *args],
        cwd=str(ROOT), capture_output=True, text=True, timeout=300,
    )


def _sha256(path: Path) -> str:
    digest = hashlib.sha256()
    with open(path, "rb") as handle:
        for chunk in iter(lambda: handle.read(1 << 20), b""):
            digest.update(chunk)
    return digest.hexdigest()


def _bundle_name(target: str) -> str:
    return "ghc-jvm-%s-%s.tar.gz" % (VERSION, target)


def _build_dist(dist: Path) -> None:
    dist.mkdir(parents=True, exist_ok=True)
    for target in TARGETS:
        stage = dist / ("stage-" + target)
        archive = dist / _bundle_name(target)
        proc = _run_builder("--target", target, "--version", VERSION,
                            "--archive", str(archive),
                            "--stage-dir", str(stage))
        assert proc.returncode == 0, \
            "builder failed for %s: %s" % (target, proc.stderr[-2000:])


def _generate(dist: Path, out: Path) -> subprocess.CompletedProcess:
    return _run_script("--write", "--dir", str(out), "--commit",
                       FIXED_COMMIT, "--dist-dir", str(dist))


def setUpModule() -> None:
    global _SHARED_TMP, _SHARED_DIST, _SHARED_DOCS
    _SHARED_TMP = Path(tempfile.mkdtemp(prefix="installers-slsa-shared-"))
    _SHARED_DIST = _SHARED_TMP / "dist"
    _build_dist(_SHARED_DIST)
    _SHARED_DOCS = _SHARED_TMP / "installers"
    proc = _generate(_SHARED_DIST, _SHARED_DOCS)
    assert proc.returncode == 0, \
        "shared generation failed: " + proc.stderr[-2000:]


def tearDownModule() -> None:
    shutil.rmtree(_SHARED_TMP, ignore_errors=True)


def _fresh_work() -> tuple:
    tmp = Path(tempfile.mkdtemp(prefix="installers-slsa-"))
    dist = tmp / "dist"
    shutil.copytree(_SHARED_DIST, dist)
    # Only the top-level bundles travel; stage trees stay behind.
    for stage in dist.glob("stage-*"):
        shutil.rmtree(stage)
    docs = tmp / "installers"
    shutil.copytree(_SHARED_DOCS, docs)
    return tmp, dist, docs


def _read_docs(docs: Path) -> dict:
    return {name: (docs / name).read_text(encoding="utf-8")
            for name in ALL_FILES}


class InstallersSlsaRegression(unittest.TestCase):
    def test_write_is_deterministic(self) -> None:
        """Regression: two bound generations are byte-identical."""
        tmp, dist, _ = _fresh_work()
        try:
            for tag in ("a", "b"):
                out = tmp / ("gen-" + tag)
                proc = _generate(dist, out)
                self.assertEqual(proc.returncode, 0,
                                 "generation failed: " + proc.stderr[-2000:])
            for name in ALL_FILES:
                self.assertEqual(
                    (tmp / "gen-a" / name).read_bytes(),
                    (tmp / "gen-b" / name).read_bytes(),
                    "non-reproducible document: " + name)
        finally:
            shutil.rmtree(tmp, ignore_errors=True)

    def test_verify_accepts_fresh_binding(self) -> None:
        """Regression: --verify accepts the fresh set with zero stdout."""
        tmp, dist, docs = _fresh_work()
        try:
            proc = _run_script("--verify", "--dir", str(docs),
                               "--expect-commit", FIXED_COMMIT,
                               "--dist-dir", str(dist))
            self.assertEqual(proc.returncode, 0, msg=proc.stderr)
            self.assertEqual(proc.stdout, "")
        finally:
            shutil.rmtree(tmp, ignore_errors=True)

    def test_bindings_match_staged_bundle_bytes(self) -> None:
        """Regression: every binding recomputes from staged bytes."""
        mod = _load_provenance()
        real = {name: _sha256(_SHARED_DIST / name)
                for target in TARGETS
                for name in [_bundle_name(target)]}
        slsa = json.loads(
            (_SHARED_DOCS / "slsa-provenance.json").read_text(
                encoding="utf-8"))
        materials = slsa["predicate"]["runDetails"]["materials"]
        self.assertEqual(materials[0]["digest"]["gitCommit"], FIXED_COMMIT)
        bound = {entry["uri"].rsplit("/", 1)[-1]: entry["digest"]["sha256"]
                 for entry in materials[1:]}
        self.assertEqual(bound, real)
        # Commit-derived installer digests recompute without documents.
        for entry in slsa["subject"]:
            name = entry["name"]
            self.assertEqual(entry["digest"]["sha256"],
                             mod.archive_digest(name, FIXED_COMMIT),
                             "synthetic digest drift for " + name)
        sbom = json.loads(
            (_SHARED_DOCS / "sbom.spdx.json").read_text(encoding="utf-8"))
        spdx = {}
        for package in sbom["packages"]:
            for row in package.get("checksums", []):
                if row.get("algorithm") == "SHA256":
                    spdx[package["name"]] = row["checksumValue"]
        for name, digest in real.items():
            self.assertEqual(spdx.get(name), digest,
                             "SPDX binding drift for " + name)
        cyclone = json.loads(
            (_SHARED_DOCS / "sbom.cyclonedx.json").read_text(
                encoding="utf-8"))
        cy = {}
        for component in cyclone["components"]:
            for row in component.get("hashes", []):
                if row.get("alg") == "SHA-256":
                    cy[component["name"]] = row["content"]
        for name, digest in real.items():
            self.assertEqual(cy.get(name), digest,
                             "CycloneDX binding drift for " + name)
        flake = json.loads(
            (_SHARED_DOCS / "flake-outputs.json").read_text(
                encoding="utf-8"))
        bundles = {name: cell["sha256"]
                   for name, cell in flake["sourceBundles"].items()}
        self.assertEqual(bundles, real)

    def test_gnu_alias_names_resolve(self) -> None:
        """Regression: GNU-triple alias bundle names bind identically."""
        mod = _load_provenance()
        self.assertEqual(set(mod.REPO_TARGET_OF),
                         set(GNU_TRIPLES.values()))
        tmp = Path(tempfile.mkdtemp(prefix="installers-slsa-gnu-"))
        try:
            dist = tmp / "dist"
            dist.mkdir()
            for target, gnu in GNU_TRIPLES.items():
                shutil.copy2(_SHARED_DIST / _bundle_name(target),
                             dist / ("ghc-jvm-%s-%s.tar.gz" % (VERSION, gnu)))
            out = tmp / "installers"
            proc = _generate(dist, out)
            self.assertEqual(proc.returncode, 0,
                             "GNU-alias generation failed: "
                             + proc.stderr[-2000:])
            check = _run_script("--verify", "--dir", str(out),
                                "--expect-commit", FIXED_COMMIT,
                                "--dist-dir", str(dist))
            self.assertEqual(check.returncode, 0, msg=check.stderr)
            self.assertEqual(check.stdout, "")
        finally:
            shutil.rmtree(tmp, ignore_errors=True)


class InstallersSlsaPositive(unittest.TestCase):
    def test_all_documents_present_with_required_fields(self) -> None:
        """Positive (+): every installer/provenance document is complete."""
        docs = _read_docs(_SHARED_DOCS)
        for name in ALL_FILES:
            self.assertTrue((_SHARED_DOCS / name).is_file(), msg=name)

        winget = docs["winget.yaml"]
        for field in ("Version:", "InstallerUrl:", "InstallerSha256:"):
            self.assertIn(field, winget)
        self.assertIn('Platform="x64"', docs["jvm-ghc.wxs"])
        self.assertIn("3F2504E0-4F89-11D3-9A0C-0305E82C3301",
                      docs["jvm-ghc.wxs"])
        for arch in ("arm64", "x86_64"):
            self.assertIn(arch, docs["distribution.xml"])
        self.assertIn("ABCD1234EF", docs["distribution.xml"])
        packageinfo = docs["PackageInfo.xml"]
        self.assertIn('identifier="com.zw3rk.jvm-ghc"', packageinfo)
        self.assertIn("ABCD1234EF", packageinfo)
        cask = docs["jvm-ghc-cask.rb"]
        self.assertIn('cask "jvm-ghc"', cask)
        self.assertIn("ABCD1234EF", cask)
        self.assertIn("USER 65532", docs["Containerfile"])

        slsa = json.loads(docs["slsa-provenance.json"])
        self.assertIn("slsa.dev/provenance/v1", slsa["predicateType"])
        ext = slsa["predicate"]["buildDefinition"]["externalParameters"]
        self.assertEqual((ext["ghc"], ext["jdk"]), ("9.14", "25"))
        commit = slsa["predicate"]["runDetails"]["materials"][0][
            "digest"]["gitCommit"]
        self.assertRegex(commit, r"\A[0-9a-f]{40}\Z")
        self.assertEqual(len(slsa["subject"]), 4)

        sbom = json.loads(docs["sbom.spdx.json"])
        self.assertEqual(sbom["spdxVersion"], "SPDX-2.3")
        licenses = ({pkg.get("licenseConcluded") for pkg in sbom["packages"]}
                    | {pkg.get("licenseDeclared") for pkg in sbom["packages"]})
        self.assertEqual(licenses, {"Apache-2.0"})

        cyclone = json.loads(docs["sbom.cyclonedx.json"])
        self.assertEqual(cyclone["bomFormat"], "CycloneDX")
        cy_licenses = set()
        for component in cyclone["components"]:
            for entry in component.get("licenses", []):
                cy_licenses.add(entry.get("license", {}).get("id"))
        self.assertEqual(cy_licenses, {"Apache-2.0"})

        flake = json.loads(docs["flake-outputs.json"])
        self.assertEqual(flake["version"], VERSION)
        for target, cell in flake["targets"].items():
            self.assertEqual(cell["gnuTriple"], GNU_TRIPLES[target],
                             "GNU triple drift for " + target)

        for name in ("oci-manifest.json", "oci-config.json",
                     "flake-outputs.json", "sbom.spdx.json",
                     "sbom.cyclonedx.json", "slsa-provenance.json"):
            parsed = json.loads(docs[name])
            self.assertEqual(
                docs[name], json.dumps(parsed, sort_keys=True, indent=2)
                + "\n", msg=name)
        for name in ("distribution.xml", "PackageInfo.xml", "jvm-ghc.wxs"):
            ET.fromstring(docs[name])

        urls = re.findall(r"https?://[^\s\"'<>]+", " ".join(docs.values()))
        self.assertTrue(urls)
        for url in urls:
            # WiX XML namespace is a fixed identifier, never a fetched URL.
            if url == "http://schemas.microsoft.com/wix/2006/wi":
                continue
            self.assertTrue(url.startswith("https://"), msg=url)

    def test_artifact_digests_cross_linked(self) -> None:
        """Positive (+): installer digests agree across every consumer."""
        mod = _load_provenance()
        docs = _read_docs(_SHARED_DOCS)
        expected = {name: mod.archive_digest(name, FIXED_COMMIT)
                    for name in mod.ARTIFACTS}
        self.assertEqual(len(set(expected.values())), 4)
        required = {
            expected[mod.ARTIFACTS[0]]: ("jvm-ghc.rb", "jvm-ghc-cask.rb",
                                         "distribution.xml",
                                         "PackageInfo.xml"),
            expected[mod.ARTIFACTS[1]]: ("jvm-ghc.rb", "jvm-ghc-cask.rb",
                                         "distribution.xml",
                                         "PackageInfo.xml"),
            expected[mod.ARTIFACTS[2]]: ("winget.yaml", "jvm-ghc.wxs"),
            expected[mod.ARTIFACTS[3]]: ("Containerfile",
                                         "oci-manifest.json",
                                         "oci-config.json"),
        }
        for digest, carriers in required.items():
            for carrier in carriers:
                self.assertIn(digest, docs[carrier],
                              f"{digest} missing in {carrier}")
            hits = [name for name in ALL_FILES if digest in docs[name]]
            self.assertGreaterEqual(
                len(hits), 6, msg=f"{digest} only in {hits}")


class InstallersSlsaNegative(unittest.TestCase):
    def _mutated_verify(self, mutate=None, mutate_dist=None):
        tmp, dist, docs = _fresh_work()
        self.addCleanup(shutil.rmtree, tmp, True)
        if mutate is not None:
            mutate(docs)
        if mutate_dist is not None:
            mutate_dist(dist)
        return _run_script("--verify", "--dir", str(docs),
                           "--expect-commit", FIXED_COMMIT,
                           "--dist-dir", str(dist))

    def test_tampered_bundle_byte_refused(self) -> None:
        """Negative (-): one flipped bundle byte fails closed."""
        def mutate_dist(dist: Path) -> None:
            path = dist / _bundle_name("linux-x86_64")
            raw = bytearray(path.read_bytes())
            raw[len(raw) // 2] ^= 0x01
            path.write_bytes(bytes(raw))

        proc = self._mutated_verify(mutate_dist=mutate_dist)
        self.assertNotEqual(proc.returncode, 0)
        self.assertEqual(proc.stdout, "")
        self.assertIn("digest mismatch", proc.stderr)

    def test_missing_platform_archive_refused(self) -> None:
        """Negative (-): a missing platform bundle fails closed."""
        def mutate_dist(dist: Path) -> None:
            (dist / _bundle_name("windows-x86_64")).unlink()

        proc = self._mutated_verify(mutate_dist=mutate_dist)
        self.assertNotEqual(proc.returncode, 0)
        self.assertEqual(proc.stdout, "")
        self.assertIn("missing platform", proc.stderr)

    def test_tampered_installer_digest_refused(self) -> None:
        """Negative (-): a forged InstallerSha256 fails closed."""
        def mutate(docs: Path) -> None:
            path = docs / "winget.yaml"
            text = path.read_text(encoding="utf-8")
            match = re.search(r"InstallerSha256: ([0-9a-f]{64})", text)
            assert match is not None
            bad = ("0" if match.group(1)[0] != "0" else "1") \
                + match.group(1)[1:]
            path.write_text(text.replace(match.group(1), bad),
                            encoding="utf-8")

        proc = self._mutated_verify(mutate=mutate)
        self.assertNotEqual(proc.returncode, 0)
        self.assertEqual(proc.stdout, "")
        self.assertIn("digest mismatch", proc.stderr)

    def test_http_url_refused(self) -> None:
        """Negative (-): an http:// URL fails closed."""
        def mutate(docs: Path) -> None:
            path = docs / "jvm-ghc.rb"
            text = path.read_text(encoding="utf-8")
            self.assertIn("https://", text)
            path.write_text(text.replace("https://", "http://", 1),
                            encoding="utf-8")

        proc = self._mutated_verify(mutate=mutate)
        self.assertNotEqual(proc.returncode, 0)
        self.assertEqual(proc.stdout, "")
        self.assertIn("non-HTTPS", proc.stderr)

    def test_spdx_license_drift_refused(self) -> None:
        """Negative (-): GPL drift in the SPDX SBOM fails closed."""
        def mutate(docs: Path) -> None:
            path = docs / "sbom.spdx.json"
            payload = json.loads(path.read_text(encoding="utf-8"))
            payload["packages"][0]["licenseConcluded"] = "GPL-3.0-only"
            path.write_text(
                json.dumps(payload, sort_keys=True, indent=2) + "\n",
                encoding="utf-8")

        proc = self._mutated_verify(mutate=mutate)
        self.assertNotEqual(proc.returncode, 0)
        self.assertEqual(proc.stdout, "")
        self.assertIn("license drift", proc.stderr)

    def test_cyclonedx_license_drift_refused(self) -> None:
        """Negative (-): GPL drift in the CycloneDX SBOM fails closed."""
        def mutate(docs: Path) -> None:
            path = docs / "sbom.cyclonedx.json"
            payload = json.loads(path.read_text(encoding="utf-8"))
            payload["components"][0]["licenses"] = [
                {"license": {"id": "GPL-3.0-only"}}]
            path.write_text(
                json.dumps(payload, sort_keys=True, indent=2) + "\n",
                encoding="utf-8")

        proc = self._mutated_verify(mutate=mutate)
        self.assertNotEqual(proc.returncode, 0)
        self.assertEqual(proc.stdout, "")
        self.assertIn("license drift", proc.stderr)

    def test_dirty_source_refused(self) -> None:
        """Negative (-): a dirty/unpinned source commit fails closed."""
        def mutate(docs: Path) -> None:
            path = docs / "slsa-provenance.json"
            payload = json.loads(path.read_text(encoding="utf-8"))
            payload["predicate"]["runDetails"]["materials"][0]["digest"][
                "gitCommit"] = "dirty-unpinned-tree"
            path.write_text(
                json.dumps(payload, sort_keys=True, indent=2) + "\n",
                encoding="utf-8")

        proc = self._mutated_verify(mutate=mutate)
        self.assertNotEqual(proc.returncode, 0)
        self.assertEqual(proc.stdout, "")
        self.assertIn("dirty/unpinned", proc.stderr)

    def test_invalid_distribution_xml_refused(self) -> None:
        """Negative (-): malformed Distribution XML fails closed."""
        def mutate(docs: Path) -> None:
            path = docs / "distribution.xml"
            path.write_text(path.read_text(encoding="utf-8") + "<broken",
                            encoding="utf-8")

        proc = self._mutated_verify(mutate=mutate)
        self.assertNotEqual(proc.returncode, 0)
        self.assertEqual(proc.stdout, "")
        self.assertIn("invalid XML", proc.stderr)

    def test_truncated_cyclonedx_json_refused(self) -> None:
        """Negative (-): truncated CycloneDX JSON fails closed."""
        def mutate(docs: Path) -> None:
            path = docs / "sbom.cyclonedx.json"
            raw = path.read_text(encoding="utf-8")
            path.write_text(raw[:len(raw) // 2], encoding="utf-8")

        proc = self._mutated_verify(mutate=mutate)
        self.assertNotEqual(proc.returncode, 0)
        self.assertEqual(proc.stdout, "")
        self.assertIn("invalid JSON", proc.stderr)

    def test_unbound_docs_rejected_with_dist_dir(self) -> None:
        """Negative (-): synthetic docs fail closed when bound to bundles."""
        tmp = Path(tempfile.mkdtemp(prefix="installers-slsa-unbound-"))
        self.addCleanup(shutil.rmtree, tmp, True)
        dist = tmp / "dist"
        shutil.copytree(_SHARED_DIST, dist)
        for stage in dist.glob("stage-*"):
            shutil.rmtree(stage)
        docs = tmp / "synthetic"
        docs.mkdir()
        proc = _run_script("--write", "--dir", str(docs),
                           "--commit", FIXED_COMMIT)
        self.assertEqual(proc.returncode, 0, msg=proc.stderr)
        check = _run_script("--verify", "--dir", str(docs),
                            "--expect-commit", FIXED_COMMIT,
                            "--dist-dir", str(dist))
        self.assertNotEqual(check.returncode, 0)
        self.assertEqual(check.stdout, "")
        self.assertIn("missing platform binding", check.stderr)


if __name__ == "__main__":
    unittest.main()
