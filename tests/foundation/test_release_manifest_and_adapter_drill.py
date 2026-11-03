#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Release manifest, SPDX SBOM, patch inventory, and adapter drill checks.

``scripts/build_release_manifest.py --write`` produces the four documents in
``docs/release/``; ``--check`` refuses anything stale byte-for-byte. This
suite pins the load-bearing properties independently (hashes recomputed here
with hashlib/subprocess, not copied from the generator):

- ``--check`` succeeds and all four documents exist and are non-empty.
- ``build_bundle()`` output validates clean through ``validate_release_bundle``
  (the in-memory bundle round trip).
- Normative artifact digests and component tree counts/digests match the
  live tracked tree.
- The two serialization-determinism passes agree and are marked
  deterministic, with the detached-rebuild scope note.
- The SBOM is SPDX 2.3 with valid 64-hex SHA256 checksums on every
  content-hash package and file entry (the three nixpkgs-attribute packages
  omit checksums and state nixpkgs provenance in sourceInfo), truthful
  suppliers, a root-digest document namespace, and
  DESCRIBES/DEPENDS_ON/CONTAINS relationships.
- The patch inventory lists every tracked ``patches/ghc/`` file with its
  live digest, per-file purpose, and zero GHC compiler-internal imports in
  the backend/RTS trees (detected with the L1 pattern).
- The adapter drill positive leg passes real JSTG validation on genuinely
  translated input (variant digests differ) and the negative leg refuses
  through the real ``refuse.classify_text``.
- Single mutations of artifact hashes, tree digests, SBOM checksums,
  determinism, and drill verdicts are each rejected by
  validate_release_bundle.
"""
from __future__ import annotations

import base64
import copy
import hashlib
import json
import re
import subprocess
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
sys.path.insert(0, str(ROOT))

import build_release_manifest as brm  # noqa: E402
import jstg2.validate as jstg_validate  # noqa: E402

SCRIPT = ROOT / "scripts" / "build_release_manifest.py"
RELEASE_DIR = ROOT / "docs" / "release"
MANIFEST_PATH = RELEASE_DIR / "RELEASE-MANIFEST.json"
SBOM_PATH = RELEASE_DIR / "SBOM.spdx.json"
INVENTORY_PATH = RELEASE_DIR / "PATCH-INVENTORY.md"
DRILL_PATH = RELEASE_DIR / "NEXT-GHC-ADAPTER-DRILL.md"

HEX64 = re.compile(r"^[0-9a-f]{64}$")
L1_PATTERN = r"^\s*import\s+(?:qualified\s+)?(?:\{-#\s*SOURCE\s*#-\}\s+)?GHC\."


def _load_manifest() -> dict:
    return json.loads(MANIFEST_PATH.read_text(encoding="utf-8"))


def _load_sbom() -> dict:
    return json.loads(SBOM_PATH.read_text(encoding="utf-8"))


def _tracked(rel: str) -> list[str]:
    proc = subprocess.run(
        ["git", "ls-files", "--", rel],
        cwd=str(ROOT),
        capture_output=True,
        text=True,
        check=True,
    )
    return sorted(p for p in proc.stdout.splitlines() if p)


class ReleaseManifestCheck(unittest.TestCase):
    def test_check_succeeds(self) -> None:
        proc = subprocess.run(
            [sys.executable, str(SCRIPT), "--check"],
            cwd=str(ROOT),
            capture_output=True,
            text=True,
        )
        self.assertEqual(proc.returncode, 0, f"--check failed:\n{proc.stderr}")

    def test_build_bundle_and_validate_round_trip(self) -> None:
        manifest, sbom, inventory_md, drill_md = brm.build_bundle()
        self.assertEqual(brm.validate_release_bundle(manifest, sbom), [])
        self.assertTrue(inventory_md)
        self.assertTrue(drill_md)

    def test_all_four_files_exist_and_nonempty(self) -> None:
        for path in (MANIFEST_PATH, SBOM_PATH, INVENTORY_PATH, DRILL_PATH):
            self.assertTrue(path.is_file(), f"missing {path.relative_to(ROOT)}")
            self.assertGreater(path.stat().st_size, 0, f"empty {path.relative_to(ROOT)}")

    def test_spec_and_profile_bindings(self) -> None:
        doc = _load_manifest()
        self.assertEqual(doc["spec"], "goal0019-release-v1")
        self.assertEqual(doc["release_profile"]["profile_id"], "ghc-9.14-jstg-v1-jvm25-64bit")
        self.assertEqual(doc["release_profile"]["jstg_abi"], "jstg-v2")
        self.assertEqual(doc["release_profile"]["rts_abi"], "ghcjvm-rts-v1")
        self.assertEqual(doc["release_profile"]["jvm_target"], "Java 25 (classfile version 69.0)")
        self.assertEqual(doc["release_profile"]["machine_model"], "64-bit")
        self.assertEqual(doc["release_profile"]["platform_profiles"], ["pure-jvm", "native-ffm-posix"])

    def test_normative_artifact_hashes_match_live(self) -> None:
        doc = _load_manifest()
        live_manifest = json.loads((ROOT / "sources" / "manifest.json").read_text(encoding="utf-8"))
        by_id = {s["id"]: s for s in live_manifest["sources"]}
        self.assertEqual(doc["pinned_sources"]["manifest_sha256"],
                         hashlib.sha256((ROOT / "sources" / "manifest.json").read_bytes()).hexdigest())
        self.assertEqual(doc["pinned_sources"]["bindings"]["ghc_src_rev"], by_id["ghc-src"]["rev"])
        for entry in doc["normative_artifacts"]:
            live = hashlib.sha256((ROOT / entry["path"]).read_bytes()).hexdigest()
            self.assertTrue(HEX64.match(entry["sha256"]), f"malformed {entry['path']}")
            self.assertEqual(entry["sha256"], live, f"stale {entry['path']}")

    def test_component_trees_match_live(self) -> None:
        doc = _load_manifest()
        self.assertEqual(
            sorted(doc["component_trees"]),
            ["jvm/compiler", "jvm/rts", "native-hs", "packages", "patches/ghc", "primops"],
        )
        for rel_dir, tree in doc["component_trees"].items():
            # Compact summary only: counts plus the Merkle digest (M5).
            self.assertEqual(
                sorted(tree), ["file_count", "total_bytes", "tree_sha256"],
                f"keys {rel_dir}",
            )
            live_files = _tracked(rel_dir)
            self.assertEqual(tree["file_count"], len(live_files), f"count {rel_dir}")
            total = 0
            lines = []
            for rel in live_files:
                data = (ROOT / rel).read_bytes()
                total += len(data)
                digest = hashlib.sha256(data).hexdigest()
                lines.append(f"{rel}:{digest}\n")
            self.assertEqual(tree["total_bytes"], total, f"bytes {rel_dir}")
            want = hashlib.sha256("".join(lines).encode("utf-8")).hexdigest()
            self.assertEqual(tree["tree_sha256"], want, f"digest {rel_dir}")
        want_root = hashlib.sha256(
            "".join(
                f"{d}:{doc['component_trees'][d]['tree_sha256']}\n"
                for d in sorted(doc["component_trees"])
            ).encode("utf-8")
        ).hexdigest()
        self.assertEqual(doc["root_tree_sha256"], want_root)

    def test_serialization_determinism_passes_agree(self) -> None:
        doc = _load_manifest()
        det = doc["manifest_serialization_determinism"]
        self.assertTrue(det["serialization_deterministic"])
        self.assertTrue(HEX64.match(det["pass1_sha256"]))
        self.assertEqual(det["pass1_sha256"], det["pass2_sha256"])
        self.assertIn("clean-checkout", det["scope_note"])
        self.assertIn("Goal 0019", det["scope_note"])

    def test_security_scan_clean(self) -> None:
        doc = _load_manifest()
        scan = doc["security_and_credential_scan"]
        self.assertTrue(scan["clean"])
        self.assertEqual(scan["findings"], [])
        self.assertEqual(
            scan["scanned_directories"],
            ["patches/ghc", "native-hs", "jvm/compiler", "jvm/rts",
             "packages", "primops", "docs/reports"],
        )
        want_count = sum(len(_tracked(d)) for d in scan["scanned_directories"])
        self.assertEqual(scan["scanned_file_count"], want_count)
        # MEDIUM-3: generated docs/release output is not a scanned input tree.
        self.assertNotIn("docs/release", scan["scanned_directories"])
        # The manifest must not reintroduce the credential literals it guards.
        blob = MANIFEST_PATH.read_bytes().decode("utf-8")
        self.assertNotIn("PRIVATE KEY", blob)
        self.assertNotIn("AKIA", blob)

    def test_sbom_shape_and_checksums(self) -> None:
        sbom = _load_sbom()
        manifest = _load_manifest()
        self.assertEqual(sbom["spdxVersion"], "SPDX-2.3")
        self.assertEqual(sbom["dataLicense"], "CC0-1.0")
        self.assertEqual(sbom["SPDXID"], "SPDXRef-DOCUMENT")
        self.assertEqual(sbom["name"], "ghc-jvm-release-sbom")
        self.assertEqual(
            sbom["documentNamespace"],
            f"https://zw3rk.com/spdx/ghc-jvm/goal0019-release-v1/{manifest['root_tree_sha256']}",
        )
        self.assertEqual(sbom["creationInfo"]["created"], "1970-01-01T00:00:00Z")
        self.assertEqual(sbom["creationInfo"]["licenseListVersion"], "3.25")
        by_spdx = {p["SPDXID"]: p for p in sbom["packages"]}
        want = ["SPDXRef-Package-ghc-jvm"] + [
            f"SPDXRef-Package-{s}" for s in brm.SBOM_SOURCE_IDS
        ] + ["SPDXRef-Package-bouncycastle-bcprov"]
        self.assertEqual(sorted(by_spdx), sorted(want))
        # MEDIUM-2: the three nixpkgs-attribute packages omit checksums
        # (their nar_hash is the enclosing nixpkgs tree hash); every other
        # package requires non-empty 64-hex SHA256 checksums.
        for spdx_id, pkg in by_spdx.items():
            if spdx_id in brm.SBOM_SPDX_IDS_WITHOUT_CHECKSUMS:
                self.assertNotIn("checksums", pkg, f"must omit checksums {spdx_id}")
                continue
            self.assertTrue(pkg.get("checksums"), f"empty checksums {spdx_id}")
            for checksum in pkg["checksums"]:
                self.assertEqual(checksum["algorithm"], "SHA256")
                self.assertTrue(HEX64.match(checksum["checksumValue"]), spdx_id)
        # The nixpkgs-attribute packages omit checksums and use NOASSERTION
        # download locations (their origins are not URLs).
        for spdx_id in brm.SBOM_SPDX_IDS_WITHOUT_CHECKSUMS:
            pkg = by_spdx[spdx_id]
            self.assertEqual(pkg.get("checksums", []), [])
            self.assertEqual(pkg["downloadLocation"], "NOASSERTION", spdx_id)
        # LOW-3: valid SPDX 2.3 license expressions and truthful suppliers.
        self.assertEqual(
            by_spdx["SPDXRef-Package-jdk25"]["licenseConcluded"],
            "GPL-2.0-only WITH Classpath-exception-2.0",
        )
        self.assertEqual(
            by_spdx["SPDXRef-Package-jdk-classfile-api"]["licenseConcluded"],
            "GPL-2.0-only WITH Classpath-exception-2.0",
        )
        self.assertEqual(
            by_spdx["SPDXRef-Package-ghc-src"]["supplier"],
            "Organization: The Glasgow Haskell Compiler Team (stable-haskell fork)",
        )
        self.assertIn(
            "nixpkgs#haskell.compiler.ghc984",
            by_spdx["SPDXRef-Package-bootstrap-ghc"]["sourceInfo"],
        )
        self.assertIn(
            "nixpkgs#temurin-bin-25",
            by_spdx["SPDXRef-Package-jdk25"]["sourceInfo"],
        )
        self.assertIn(
            "java.lang.classfile",
            by_spdx["SPDXRef-Package-jdk-classfile-api"]["sourceInfo"],
        )
        root_values = [c["checksumValue"] for c in by_spdx["SPDXRef-Package-ghc-jvm"]["checksums"]]
        self.assertIn(manifest["root_tree_sha256"], root_values)
        self.assertEqual(
            by_spdx["SPDXRef-Package-ghc-jvm"]["supplier"],
            "Person: Moritz Angermann (moritz@zw3rk.com)",
        )
        for spdx_id, pkg in by_spdx.items():
            if spdx_id != "SPDXRef-Package-ghc-jvm":
                self.assertNotEqual(
                    pkg["supplier"], "Person: Moritz Angermann (moritz@zw3rk.com)",
                    spdx_id,
                )
        for entry in sbom["files"]:
            live = hashlib.sha256((ROOT / entry["fileName"]).read_bytes()).hexdigest()
            values = [c["checksumValue"] for c in entry["checksums"]]
            self.assertIn(live, values, f"stale SBOM file {entry['fileName']}")
            self.assertEqual(entry["licenseConcluded"], "Apache-2.0")
        rels = sbom["relationships"]
        rel_types = {(r["spdxElementId"], r["relationshipType"]) for r in rels}
        self.assertIn(("SPDXRef-DOCUMENT", "DESCRIBES"), rel_types)
        depends = {
            r["relatedSpdxElement"]
            for r in rels
            if r["relationshipType"] == "DEPENDS_ON"
        }
        for spdx_id in want[1:]:
            self.assertIn(spdx_id, depends, f"no DEPENDS_ON for {spdx_id}")
        contains = {
            r["relatedSpdxElement"]
            for r in rels
            if r["relationshipType"] == "CONTAINS"
        }
        for entry in sbom["files"]:
            self.assertIn(entry["SPDXID"], contains, f"no CONTAINS for {entry['fileName']}")

    def test_sbom_upstream_checksums_are_real(self) -> None:
        sbom = _load_sbom()
        live_manifest = json.loads((ROOT / "sources" / "manifest.json").read_text(encoding="utf-8"))
        by_id = {s["id"]: s for s in live_manifest["sources"]}
        by_spdx = {p["SPDXID"]: p for p in sbom["packages"]}
        for source_id in brm.SBOM_SOURCE_IDS:
            pkg = by_spdx[f"SPDXRef-Package-{source_id}"]
            if source_id in brm.SBOM_NIXPKGS_ATTR_SOURCE_IDS:
                # MEDIUM-2: no standalone hash exists for these; they must
                # omit checksums rather than duplicate the nixpkgs tree hash.
                self.assertNotIn("checksums", pkg, f"checksum invented for {source_id}")
                continue
            values = [c["checksumValue"] for c in pkg["checksums"]]
            source = by_id[source_id]
            if source.get("sha256"):
                want = source["sha256"]
            else:
                want = base64.b64decode(
                    source["nar_hash"][len("sha256-"):]
                ).hex()
            self.assertIn(want, values, f"invented checksum for {source_id}")
        bcprov_pkg = by_spdx["SPDXRef-Package-bouncycastle-bcprov"]
        nix_text = (ROOT / "nix" / "bcprov-1.83.nix").read_text(encoding="utf-8")
        hex_match = re.search(r"SHA256 \(hex\): ([0-9a-f]{64})", nix_text)
        self.assertIsNotNone(hex_match)
        assert hex_match is not None
        values = [c["checksumValue"] for c in bcprov_pkg["checksums"]]
        self.assertIn(hex_match.group(1), values)
        urls = re.findall(r'"(https://[^"]+/bcprov-jdk18on-1\.83\.jar)"', nix_text)
        self.assertIn(bcprov_pkg["downloadLocation"], urls)

    def test_patch_inventory_lists_every_tracked_file(self) -> None:
        text = INVENTORY_PATH.read_text(encoding="utf-8")
        tracked = _tracked("patches/ghc")
        self.assertGreater(len(tracked), 100, "measured almost no patch files")
        for rel in tracked:
            live = hashlib.sha256((ROOT / rel).read_bytes()).hexdigest()
            self.assertIn(rel, text, f"inventory omits {rel}")
            self.assertIn(live, text, f"inventory has stale digest for {rel}")
            self.assertIn("purpose:`", text)
            self.assertIn("version_scope:`ghc-9.14`", text)
        self.assertIn("ghc_internal_imports_in_backend_rts: `0`", text)

    def test_patch_line_counts_are_newline_counts(self) -> None:
        inventory = brm.build_patch_inventory()
        by_path = {e["path"]: e for e in inventory["entries"]}
        for rel in _tracked("patches/ghc")[:25]:
            text = (ROOT / rel).read_text(encoding="utf-8")
            self.assertEqual(by_path[rel]["lines"], len(text.splitlines()), rel)

    def test_unknown_patch_group_raises(self) -> None:
        with self.assertRaises(ValueError):
            brm.patch_group_for("patches/ghc/brand-new-dir/some-file.py")

    def test_no_ghc_internal_imports_in_backend_rts(self) -> None:
        # Detection uses the exact L1 pattern.
        self.assertEqual(brm.HS_GHC_INTERNAL_RE.pattern, L1_PATTERN)
        audit = brm.audit_backend_rts_ghc_imports()
        self.assertEqual(audit["total"], 0, f"compiler-internal imports: {audit['hits']}")
        # Independent recomputation with the L1 pattern plus surface split.
        hs_re = re.compile(L1_PATTERN, re.M)
        internal: list[str] = []
        for rel_dir in ("jvm/compiler", "jvm/rts", "native-hs"):
            for rel in _tracked(rel_dir):
                if not rel.endswith(".hs"):
                    continue
                text = (ROOT / rel).read_text(encoding="utf-8", errors="strict")
                for match in hs_re.finditer(text):
                    lineno = text[: match.end()].count("\n") + 1
                    module = brm._ghc_module_of_import(
                        text.splitlines()[lineno - 1].strip()
                    )
                    if not brm._is_boot_library_surface(module):
                        internal.append(f"{rel}:{lineno}")
        self.assertEqual(internal, [])

    def test_adapter_drill_positive_leg_passes_real_validation(self) -> None:
        doc = _load_manifest()
        drill = doc["next_ghc_adapter_drill"]
        pos = drill["positive_leg"]
        self.assertTrue(pos["valid"])
        self.assertEqual(pos["validation_error_count"], 0)
        self.assertEqual(pos["variant_validation_error_count"], 0)
        self.assertTrue(pos["sensitivity_digests_differ"])
        self.assertNotEqual(pos["canonical_sha256"], pos["variant_sensitivity_sha256"])
        # MEDIUM-1: recorded translated-AST and interface-hash fields.
        self.assertTrue(pos["base_translated_ast_ok"])
        self.assertEqual(pos["base_drillAdd_op"], "+#")
        self.assertEqual(pos["base_drillAdd_lits"], [40, 2])
        self.assertTrue(pos["variant_translated_ast_ok"])
        self.assertTrue(pos["variant_interface_hash_matches_base"])
        self.assertEqual(pos["variant_drillAdd_op"], "+#")
        self.assertEqual(pos["variant_drillAdd_lits"], [99, 2])
        self.assertTrue(pos["op_variant_translated_ast_ok"])
        self.assertTrue(pos["op_variant_interface_hash_matches_base"])
        self.assertEqual(pos["op_variant_drillAdd_op"], "*#")
        self.assertEqual(pos["op_variant_validation_error_count"], 0)
        self.assertTrue(pos["op_variant_sensitivity_digests_differ"])
        self.assertNotEqual(
            pos["op_variant_sensitivity_sha256"], pos["canonical_sha256"]
        )
        self.assertNotEqual(
            pos["op_variant_sensitivity_sha256"], pos["variant_sensitivity_sha256"]
        )
        self.assertTrue(pos["runs_byte_identical"])
        self.assertEqual(pos["backend_rts_files_modified"], 0)
        self.assertEqual(pos["positive_input"], brm.GHC916_PREVIEW_POSITIVE_INPUT)
        live_doc = brm.adapt_ghc916_preview_to_jstg(
            copy.deepcopy(brm.GHC916_PREVIEW_POSITIVE_INPUT)
        )
        live_bytes = brm._canonical_doc_bytes(live_doc)
        self.assertEqual(hashlib.sha256(live_bytes).hexdigest(), pos["canonical_sha256"])
        self.assertEqual(jstg_validate.validate(live_bytes), [])

    def test_adapter_drill_negative_leg_refuses(self) -> None:
        doc = _load_manifest()
        neg = doc["next_ghc_adapter_drill"]["negative_leg"]
        self.assertTrue(neg["refused"])
        self.assertTrue(neg["diagnostic"])
        self.assertIn(brm.DRILL_UNMAPPED_PRIMOP, neg["diagnostic"])
        classification = neg["classification"]
        self.assertEqual(classification["verdict"], "refuse")
        self.assertEqual(classification["reason"], "unclassified-stg-form")
        self.assertIn(brm.DRILL_UNMAPPED_PRIMOP, classification["unclassified_forms"])
        self.assertTrue(neg["adapter_value_error_on_unmapped_primop"])
        live = brm.classify_negative_dump(brm.GHC916_PREVIEW_NEGATIVE_DUMP)
        self.assertEqual(live["verdict"], "refuse")
        self.assertEqual(live["reason"], "unclassified-stg-form")
        self.assertIn(brm.DRILL_UNMAPPED_PRIMOP, live["unclassified_forms"])
        bad = copy.deepcopy(brm.GHC916_PREVIEW_POSITIVE_INPUT)
        bad["ghc916_top_binds"][0]["body_v916"]["primop_v916"] = brm.DRILL_UNMAPPED_PRIMOP
        with self.assertRaises(ValueError):
            brm.adapt_ghc916_preview_to_jstg(bad)

    def test_adapter_never_reads_pinned_fixture(self) -> None:
        # LOW-2: guard every Path read entry point, not just read_bytes.
        seen: list[str] = []
        real_read_bytes = Path.read_bytes
        real_read_text = Path.read_text
        real_open = Path.open

        def spy_bytes(self: Path, *args, **kwargs):  # type: ignore[no-untyped-def]
            if self.name == "pos.C5Unar-O0.json":
                seen.append(str(self))
            return real_read_bytes(self, *args, **kwargs)

        def spy_text(self: Path, *args, **kwargs):  # type: ignore[no-untyped-def]
            if self.name == "pos.C5Unar-O0.json":
                seen.append(str(self))
            return real_read_text(self, *args, **kwargs)

        def spy_open(self: Path, *args, **kwargs):  # type: ignore[no-untyped-def]
            if self.name == "pos.C5Unar-O0.json":
                seen.append(str(self))
            return real_open(self, *args, **kwargs)

        Path.read_bytes = spy_bytes  # type: ignore[method-assign]
        Path.read_text = spy_text  # type: ignore[method-assign]
        Path.open = spy_open  # type: ignore[method-assign]
        try:
            brm.adapt_ghc916_preview_to_jstg(
                copy.deepcopy(brm.GHC916_PREVIEW_POSITIVE_INPUT)
            )
            brm.adapt_ghc916_preview_to_jstg(brm.drill_variant_input())
            brm.adapt_ghc916_preview_to_jstg(brm.drill_op_variant_input())
        finally:
            Path.read_bytes = real_read_bytes  # type: ignore[method-assign]
            Path.read_text = real_read_text  # type: ignore[method-assign]
            Path.open = real_open  # type: ignore[method-assign]
        self.assertEqual(seen, [])


class ReleaseBundleMutationTests(unittest.TestCase):
    def _bundle(self) -> tuple[dict, dict]:
        return copy.deepcopy(_load_manifest()), copy.deepcopy(_load_sbom())

    def test_mutated_artifact_hash_rejected(self) -> None:
        manifest, sbom = self._bundle()
        manifest["normative_artifacts"][0]["sha256"] = "0" * 64
        self.assertTrue(brm.validate_release_bundle(manifest, sbom))

    def test_mutated_component_tree_digest_rejected(self) -> None:
        manifest, sbom = self._bundle()
        first = sorted(manifest["component_trees"])[0]
        manifest["component_trees"][first]["tree_sha256"] = "1" * 64
        self.assertTrue(brm.validate_release_bundle(manifest, sbom))

    def test_mutated_sbom_file_checksum_rejected(self) -> None:
        manifest, sbom = self._bundle()
        sbom["files"][0]["checksums"] = [
            {"algorithm": "SHA256", "checksumValue": "2" * 64}
        ]
        self.assertTrue(brm.validate_release_bundle(manifest, sbom))

    def test_mutated_sbom_package_checksum_rejected(self) -> None:
        manifest, sbom = self._bundle()
        sbom["packages"][1]["checksums"] = [
            {"algorithm": "SHA256", "checksumValue": "3" * 64}
        ]
        self.assertTrue(brm.validate_release_bundle(manifest, sbom))

    def test_empty_sbom_checksums_rejected(self) -> None:
        manifest, sbom = self._bundle()
        sbom["packages"][1]["checksums"] = []
        self.assertTrue(brm.validate_release_bundle(manifest, sbom))
        manifest, sbom = self._bundle()
        sbom["files"][0]["checksums"] = []
        self.assertTrue(brm.validate_release_bundle(manifest, sbom))

    def test_broken_serialization_determinism_rejected(self) -> None:
        manifest, sbom = self._bundle()
        manifest["manifest_serialization_determinism"][
            "serialization_deterministic"
        ] = False
        self.assertTrue(brm.validate_release_bundle(manifest, sbom))

    def test_flipped_positive_leg_rejected(self) -> None:
        manifest, sbom = self._bundle()
        manifest["next_ghc_adapter_drill"]["positive_leg"]["valid"] = False
        self.assertTrue(brm.validate_release_bundle(manifest, sbom))

    def test_flipped_negative_leg_rejected(self) -> None:
        manifest, sbom = self._bundle()
        manifest["next_ghc_adapter_drill"]["negative_leg"]["refused"] = False
        self.assertTrue(brm.validate_release_bundle(manifest, sbom))

    def test_broken_spdx_version_rejected(self) -> None:
        manifest, sbom = self._bundle()
        sbom["spdxVersion"] = "SPDX-2.2"
        self.assertTrue(brm.validate_release_bundle(manifest, sbom))

    def test_adapter_input_variation_changes_valid_digest(self) -> None:
        # MEDIUM-1: interface.hash is header-only while the translated binds
        # AST carries the variant literals/primops.
        base_doc = brm.adapt_ghc916_preview_to_jstg(
            copy.deepcopy(brm.GHC916_PREVIEW_POSITIVE_INPUT)
        )
        base_bytes = brm._canonical_doc_bytes(base_doc)
        self.assertEqual(jstg_validate.validate(base_bytes), [])
        base_sha = hashlib.sha256(base_bytes).hexdigest()
        base_op, base_lits = brm._drill_add_op_and_lits(base_doc)
        self.assertEqual(base_op, "+#")
        self.assertEqual(base_lits, [40, 2])
        lit_variant = copy.deepcopy(brm.GHC916_PREVIEW_POSITIVE_INPUT)
        lit_variant["ghc916_top_binds"][0]["body_v916"]["args_v916"][0][
            "lit_int"
        ] = 99
        lit_doc = brm.adapt_ghc916_preview_to_jstg(lit_variant)
        lit_bytes = brm._canonical_doc_bytes(lit_doc)
        self.assertEqual(jstg_validate.validate(lit_bytes), [])
        self.assertNotEqual(hashlib.sha256(lit_bytes).hexdigest(), base_sha)
        self.assertEqual(
            lit_doc["interface"]["hash"], base_doc["interface"]["hash"]
        )
        lit_op, lit_lits = brm._drill_add_op_and_lits(lit_doc)
        self.assertEqual(lit_op, "+#")
        self.assertEqual(lit_lits, [99, 2])
        self.assertNotIn(40, lit_lits)
        op_variant = copy.deepcopy(brm.GHC916_PREVIEW_POSITIVE_INPUT)
        op_variant["ghc916_top_binds"][0]["body_v916"]["primop_v916"] = "IntMul916#"
        op_doc = brm.adapt_ghc916_preview_to_jstg(op_variant)
        op_bytes = brm._canonical_doc_bytes(op_doc)
        self.assertEqual(jstg_validate.validate(op_bytes), [])
        op_sha = hashlib.sha256(op_bytes).hexdigest()
        self.assertNotEqual(op_sha, base_sha)
        self.assertNotEqual(op_sha, hashlib.sha256(lit_bytes).hexdigest())
        self.assertEqual(op_doc["interface"]["hash"], base_doc["interface"]["hash"])
        op_op, _ = brm._drill_add_op_and_lits(op_doc)
        self.assertEqual(op_op, "*#")
        self.assertNotEqual(op_op, "+#")


if __name__ == "__main__":
    unittest.main()
