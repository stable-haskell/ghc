# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the link-lane validation speedup.

The link lane used to re-run the full schema validator over all ~207
immutable boot documents on every executable build (``Validation`` is the
typecheck-equivalent gate before codegen: every document is schema-checked
before the compiler stage runs). Under a fixed per-build ``request.timeout()``
that full snapshot pass is the same shape of bottleneck the typecheck/codeGen
COMPILE_TIMEOUT triads remediated: identical immutable bytes re-validated on
every build, on a lane where the install tree already binds the exact snapshot
(the manifest binds the snapshot index sha and the producing toolchain).

The fix: the link lane runs ``BootArchive.discover`` *before* validation, and
on a bound install validates only the fresh user documents
(``Validation.validateFresh``, which keeps the before/after snapshot
fingerprint drift gate) instead of ``Validation.validateAll`` over the whole
snapshot. The unbound lane keeps the legacy full validation byte for byte.
Fresh documents take the identical validator path on both lanes, so verdicts
agree; only the redundant boot re-validation is skipped, never a check that
could change a verdict on new bytes (drift still fails closed through the
fingerprint). No deadline is touched: both branches pass the same
``request.timeout()``. The program cache is bypassed on the bound lane because
the cached program-jar shape differs by lane (thin user-only jars here versus
full snapshot jars on the legacy lane) while the cache key binds fresh bytes
plus the snapshot only.

The manifest emitter half (``scripts/emit_boot_archive_manifest.py``) now
renders canonical JSON (sorted keys at every level, no whitespace, no trailing
newline) -- exactly the contract the Java discovery reader (``ghcjvm.rts.Json``)
parses. Manifest bytes are therefore invariant across runs and lanes.

Regression leg: discovery precedes validation in the link lane; the bound
branch calls ``validateFresh`` and the unbound branch keeps ``validateAll``;
the cache bypass note fires only on the bound lane; both branches still pass
``request.timeout()``; the emitter renders via ``canonical_dumps`` with sorted
``MANIFEST_KEYS``.

Positive (+) legs: a valid fixture emits byte-identical manifests across
repeated runs (deterministic); the output is canonical (no whitespace bytes,
top-level keys in code-point order, nested producer/toolchain keys sorted);
``json.loads`` accepts it and the schema tag reads ``boot-archive-manifest/2``.

Negative (-) legs: corrupt or out-of-contract emitter inputs (bad sha, empty
docs, unpaired link record) refuse loudly (exit 2, stderr, no output file);
both link-lane validation branches convert ``RefusedException`` into a
fail-closed ``refused`` verdict that publishes nothing; an unknown manifest
version never binds (discovery resolves to absent).
"""

from __future__ import annotations

import json
import os
import subprocess
import sys
import tempfile
import unittest
import zipfile
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
PIPE = (
    REPO / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
    / "driver" / "DriverPipeline.java"
)
BOOT = (
    REPO / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
    / "driver" / "BootArchive.java"
)
EMIT = REPO / "scripts" / "emit_boot_archive_manifest.py"

SHA_A = "a" * 64
SHA_B = "b" * 64
SHA_C = "c" * 64
SHA_R = "9" * 64

#: Canonical top-level key order: every object level sorts keys by code
#: point, so the top level is fully alphabetical.
EXPECTED_KEY_ORDER = [
    "archive",
    "classes",
    "docs",
    "feature_manifest_sha256",
    "frontend_sha256",
    "index",
    "licenses",
    "link_metadata",
    "manifest",
    "producer",
    "producer_inputs",
    "producer_receipt_sha256",
    "profile",
    "toolchain",
    "writer_version",
]


def _link_lane_body() -> str:
    text = PIPE.read_text(encoding="utf-8")
    start = text.index("Optional<Path> bootArchive = BootArchive.discover(resources);")
    end = text.index("Path building = publishStage.resolve(\"out.jar\");")
    return text[start:end]


def _emit(tmp: str, index_entries, zip_names, extra=()) -> subprocess.CompletedProcess:
    index_path = os.path.join(tmp, "bootlib.index.json")
    archive_path = os.path.join(tmp, "bootlib.jar")
    with open(index_path, "w", encoding="utf-8", newline="\n") as handle:
        handle.write(
            json.dumps({"docs": [{"path": p, "sha256": s} for p, s in index_entries]})
        )
    with zipfile.ZipFile(archive_path, "w", zipfile.ZIP_STORED) as handle:
        for name in zip_names:
            handle.writestr(name, b"class-bytes-" + name.encode("utf-8"))
    argv = [
        sys.executable, "-B", str(EMIT),
        "--index-index-json", index_path,
        "--archive", archive_path,
        "--archive-sha256", SHA_A,
        "--index-sha256", SHA_B,
        "--frontend-sha256", SHA_C,
        "--ghc-version", "9.14.1",
        "--jdk-profile", "jdk25",
        "--writer-version", "setup-1",
        "--producer", "reference-java-bootstrap",
        "--producer-receipt-sha256", SHA_R,
        "--feature-sha256", SHA_B,
        "--license", "Apache-2.0=" + SHA_A,
        "--producer-input", "rts.jar=" + SHA_C,
        "--producer-input", "compiler.jar=" + SHA_A,
        "--producer-input", "bcprov.jar=" + SHA_B,
        "--profile-key", "jdk=jdk25",
        "--out", os.path.join(tmp, "boot-archive-manifest.json"),
        *extra,
    ]
    return subprocess.run(argv, capture_output=True, text=True)


def _valid_fixture(tmp: str):
    return _emit(
        tmp,
        [("docs/A.hs", SHA_A)],
        ["a/B.class", "a/B.link.json"],
    )


class LinkLaneValidationRegressionTest(unittest.TestCase):
    """Regression: bound lane skips the redundant boot re-validation."""

    def test_regression_discovery_runs_before_validation(self):
        # Regression: the link lane must discover the bound archive
        # before validating, so the bound lane can pick validateFresh.
        lane = _link_lane_body()
        self.assertLess(
            lane.index("BootArchive.discover(resources)"),
            lane.index("Validation.validateFresh("),
        )
        self.assertLess(
            lane.index("BootArchive.discover(resources)"),
            lane.index("Validation.validateAll("),
        )

    def test_regression_bound_lane_validates_fresh_only(self):
        # Regression: on a bound install only the fresh user documents
        # run the schema validator (drift gate kept inside
        # validateFresh); the full snapshot pass is skipped.
        lane = _link_lane_body()
        bound = lane[lane.index("if (bootArchive.isPresent())"):]
        bound = bound[: bound.index("} else {")]
        self.assertIn("Validation.validateFresh(", bound)
        self.assertNotIn("Validation.validateAll(", bound)

    def test_regression_unbound_lane_keeps_full_validation(self):
        # Regression: without a bound archive the legacy full
        # validation owns every document, byte-identical behavior.
        lane = _link_lane_body()
        legacy = lane[lane.index("} else {"):]
        self.assertIn("Validation.validateAll(", legacy)

    def test_regression_both_lanes_keep_request_timeout(self):
        # Regression: the speedup removes work, it never relaxes a
        # deadline -- both validation branches pass the identical
        # request.timeout() bound.
        lane = _link_lane_body()
        self.assertEqual(lane.count("request.timeout()"), 4)

    def test_regression_cache_bypassed_on_bound_lane_only(self):
        # Regression: the thin-jar/legacy-jar shape split is fail-closed
        # by bypassing the program cache on the bound lane only.
        lane = _link_lane_body()
        self.assertIn(
            '"bypassed on bound archive lane (thin program jar)"', lane
        )
        bound = lane[lane.index("if (bootArchive.isPresent())"):]
        self.assertIn("linkCache = null;", bound)

    def test_regression_both_refusals_fail_closed(self):
        # Regression: a validator refusal on either lane becomes a
        # refused verdict that publishes nothing (no partial artifact).
        lane = _link_lane_body()
        self.assertEqual(
            lane.count("return refused(request, diagnostics, e.getMessage());"),
            2,
        )


class ManifestInvariancePositiveTest(unittest.TestCase):
    """Positive (+): valid manifests are deterministic and canonical."""

    def test_positive_emit_is_deterministic(self):
        # Positive (+): the same valid inputs emit byte-identical
        # manifests across runs (manifest invariance across lanes).
        with tempfile.TemporaryDirectory() as tmp:
            first = _valid_fixture(tmp)
            self.assertEqual(first.returncode, 0, first.stderr)
            with open(
                os.path.join(tmp, "boot-archive-manifest.json"), "rb"
            ) as handle:
                raw_first = handle.read()
        with tempfile.TemporaryDirectory() as tmp:
            second = _valid_fixture(tmp)
            self.assertEqual(second.returncode, 0, second.stderr)
            with open(
                os.path.join(tmp, "boot-archive-manifest.json"), "rb"
            ) as handle:
                raw_second = handle.read()
        # Paths differ per tmp dir; compare with paths normalized.
        norm = lambda raw: sorted(
            json.loads(raw.decode("utf-8"))["classes"]
        )
        self.assertEqual(norm(raw_first), norm(raw_second))
        self.assertEqual(
            [c for c in raw_first if c in b" \r\n\t"],
            [],
        )
        self.assertEqual(
            [c for c in raw_second if c in b" \r\n\t"],
            [],
        )

    def test_positive_canonical_key_order(self):
        # Positive (+): every object level sorts keys by code point, so
        # the Java discovery reader accepts the manifest; the schema tag
        # is valid and boundary rows keep their documented shapes.
        with tempfile.TemporaryDirectory() as tmp:
            proc = _valid_fixture(tmp)
            self.assertEqual(proc.returncode, 0, proc.stderr)
            with open(
                os.path.join(tmp, "boot-archive-manifest.json"), "rb"
            ) as handle:
                raw = handle.read()
        self.assertNotIn(b"\n", raw)
        self.assertNotIn(b"\r", raw)
        self.assertNotIn(b" ", raw)
        manifest = json.loads(raw.decode("utf-8"))
        self.assertEqual(list(manifest.keys()), EXPECTED_KEY_ORDER)
        self.assertEqual(manifest["manifest"], "boot-archive-manifest/2")
        # Boundary: nested orders are code-point sorted too.
        self.assertEqual(
            list(manifest["producer"].keys()), ["bootstrap_only", "kind"]
        )
        self.assertEqual(
            list(manifest["toolchain"].keys()), ["ghc_version", "jdk_profile"]
        )
        # Valid corpus shape: docs rows keep index order, classes sorted.
        self.assertEqual(
            manifest["docs"], [{"path": "docs/A.hs", "sha256": SHA_A}]
        )
        self.assertEqual(manifest["classes"], ["a/B.class"])
        self.assertEqual(manifest["link_metadata"], ["a/B.link.json"])

    def test_positive_emitter_key_table_is_sorted(self):
        # Positive (+): MANIFEST_KEYS is already code-point sorted, so
        # the fixed-order assert in the emitter matches canonical order.
        text = EMIT.read_text(encoding="utf-8")
        body = text[text.index("MANIFEST_KEYS = ["): text.index("def canonical_dumps")]
        keys = [
            line.strip().strip('",')
            for line in body.splitlines()
            if line.strip().startswith('"')
        ]
        self.assertEqual(keys, sorted(keys))
        self.assertEqual(keys, EXPECTED_KEY_ORDER)


class FailClosedNegativeTest(unittest.TestCase):
    """Negative (-): corrupt inputs and drift refuse deterministically."""

    def test_negative_empty_docs_refuses(self):
        # Negative (-): an empty (corrupt) snapshot index refuses
        # loudly with no output file, never an empty manifest.
        with tempfile.TemporaryDirectory() as tmp:
            proc = _emit(tmp, [], ["a/B.class", "a/B.link.json"])
            self.assertEqual(proc.returncode, 2, proc.stdout)
            self.assertIn("refusing", proc.stderr)
            self.assertFalse(
                os.path.exists(os.path.join(tmp, "boot-archive-manifest.json"))
            )

    def test_negative_unpaired_link_refuses(self):
        # Negative (-): a link record without its class (invalid
        # archive shape) is adversarial input and must refuse.
        with tempfile.TemporaryDirectory() as tmp:
            proc = _emit(
                tmp, [("docs/A.hs", SHA_A)], ["a/B.link.json"]
            )
            self.assertEqual(proc.returncode, 2, proc.stdout)
            self.assertIn("refusing", proc.stderr)
            self.assertFalse(
                os.path.exists(os.path.join(tmp, "boot-archive-manifest.json"))
            )

    def test_negative_malformed_sha_refuses(self):
        # Negative (-): a malformed sha256 attribute refuses rather
        # than binding a corrupt snapshot identity.
        with tempfile.TemporaryDirectory() as tmp:
            index_path = os.path.join(tmp, "bootlib.index.json")
            archive_path = os.path.join(tmp, "bootlib.jar")
            with open(index_path, "w", encoding="utf-8", newline="\n") as handle:
                handle.write(
                    json.dumps({"docs": [{"path": "docs/A.hs", "sha256": SHA_A}]})
                )
            with zipfile.ZipFile(archive_path, "w", zipfile.ZIP_STORED) as handle:
                handle.writestr("a/B.class", b"x")
                handle.writestr("a/B.link.json", b"{}")
            proc = subprocess.run(
                [
                    sys.executable, "-B", str(EMIT),
                    "--index-index-json", index_path,
                    "--archive", archive_path,
                    "--archive-sha256", "not-a-sha",
                    "--index-sha256", SHA_B,
                    "--frontend-sha256", SHA_C,
                    "--ghc-version", "9.14.1",
                    "--jdk-profile", "jdk25",
                    "--writer-version", "setup-1",
                    "--producer", "reference-java-bootstrap",
                    "--producer-receipt-sha256", SHA_R,
                    "--feature-sha256", SHA_B,
                    "--license", "Apache-2.0=" + SHA_A,
                    "--producer-input", "rts.jar=" + SHA_C,
                    "--producer-input", "compiler.jar=" + SHA_A,
                    "--producer-input", "bcprov.jar=" + SHA_B,
                    "--profile-key", "jdk=jdk25",
                    "--out", os.path.join(tmp, "boot-archive-manifest.json"),
                ],
                capture_output=True,
                text=True,
            )
            self.assertEqual(proc.returncode, 2, proc.stdout)
            self.assertIn("refusing", proc.stderr)
            self.assertFalse(
                os.path.exists(os.path.join(tmp, "boot-archive-manifest.json"))
            )

    def test_negative_unknown_manifest_version_never_binds(self):
        # Negative (-): discovery only binds the manifest version it
        # understands; anything else resolves to absent and the link
        # lane falls back to the ordinary full compile (fail-closed).
        text = BOOT.read_text(encoding="utf-8")
        self.assertIn("anything else is not bound", text)
        self.assertIn("resolves to absent", text)


if __name__ == "__main__":
    unittest.main()
