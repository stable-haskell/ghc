#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the Stackage L2/L3 offload driver (slot w256-14).

``scripts/run_stackage_l2_l3_driver.py`` extends conformance beyond
L0 (``71`` packages) and L1 (``300``) to L2 (``1000``) and L3
(``3500``) by orchestrating ``scripts/run_stackage_matrix.py --layer
<L2|L3>`` across ``x86_64-linux-9`` via ``scripts/remote_ssh.sh``
(deterministic round-robin shards + provenance-gated receipt merge),
validating probe digest fidelity, canonical variant keys
(``compiler_variants.py``), and fail-closed refusal of foreign/stale
receipts (wrong host/arch, stale tool/schema/version, other-layer
cells).

(+) Positive: shard plans are deterministic round-robin mirrors of the
matrix sharding; shard argv carries ``--layer L2``/``--layer L3`` +
``--shard K/N`` and routes through ``remote_ssh.sh`` with the
canonical host; canonical variant keys pass; probe/cell digests
verify; disjoint receipts merge additively with executed-rank
conflict wins; ``--dry-run``/``--check``/``--merge-receipts``/
``--execute`` (fake runner) all succeed hermetically for both layers.

(-) Negative: bad ``--layer`` values, unknown/duplicate variant keys,
foreign hosts/arches, stale ``tool``/``schema``/``tool_version``,
unknown cell variants, non-canonical layers, other-layer cells,
tampered suite-stdout digests, bad shard counts, unknown
``--remote-host`` values, and malformed package entries all fail
closed (problem lists / ``ValueError`` / exit 2) without writing
``--out``.

(regression): L0/L1/matrix contracts are untouched
(``VARIANT_ORDER``, ``VARIANT_TOOLCHAIN`` coverage,
``STACKAGE_LAYERS`` counts, ``parse_layer``/``parse_shard``/
``select_packages`` semantics, probe-kernel determinism); driver
defaults stay pinned to ``L2``/``x86_64-linux-9`` and refuse L0/L1.

100% hermetic: synthetic packages/cells/receipts in temp dirs, a fake
``--execute`` runner (no SSH), no builds, no network, no remote hosts.
"""

from __future__ import annotations

import hashlib
import io
import json
import sys
import tempfile
import unittest
from contextlib import redirect_stdout
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))

import run_stackage_l2_l3_driver as l23
import run_stackage_matrix as matrix
from scripts import remote_ssh as rssh

LINUX = "x86_64-linux-9"
DARWIN = "aarch64-darwin-3.lan"


def _packages(names: list[str], layer: str = "L2") -> list[dict]:
    return [
        {"name": name, "version": "1.0.%d" % (i,), "layer": layer}
        for i, name in enumerate(names)
    ]


def _cell(pkg: str, variant: str, status: str = "PASS",
          layer: str = "L2", digest: str | None = None) -> dict:
    blob = "probe:4242\n"
    suites = [
        {"name": "spec", "status": status, "exit_code": 0,
         "stdout": blob, "stderr": ""}
    ]
    return {
        "package": pkg,
        "version": "1.0.0",
        "variant": variant,
        "wave": 0,
        "profile": "l2-test",
        "layer": layer,
        "status": status,
        "suites": suites,
        "test_suite_stdout_sha256": (
            digest if digest is not None
            else hashlib.sha256(blob.encode()).hexdigest()
        ),
        "diff_vs_stock": "PENDING",
    }


def _receipt(cells: list[dict], host: str = LINUX,
             arch: str = "x86_64-linux", layer: str = "L2", **over) -> dict:
    doc = {
        "schema": matrix.SCHEMA,
        "tool": matrix.TOOL,
        "tool_version": matrix.TOOL_VERSION,
        "shard": "1/2",
        "layer": layer,
        "packages": sorted({c["package"] for c in cells}),
        "variants": sorted({c["variant"] for c in cells}),
        "cells": {"%s\0%s" % (c["package"], c["variant"]): c
                  for c in cells},
        "summary": {"cells_total": len(cells)},
        "remote_host": host,
        "remote_arch": arch,
    }
    doc.update(over)
    return doc


def _write_packages_file(tmp: str, names: list[str]) -> str:
    path = str(Path(tmp) / "pkgs.json")
    Path(path).write_text(
        json.dumps([{"name": n, "version": "1.0.0"} for n in names]),
        encoding="utf-8",
    )
    return path


def _run_main(argv: list[str], **kw) -> tuple[int, str]:
    buf = io.StringIO()
    with redirect_stdout(buf):
        rc = l23.main(argv, **kw)
    return rc, buf.getvalue()


class PositiveL2L3Driver(unittest.TestCase):
    def test_supported_layers_and_defaults_pinned(self) -> None:
        self.assertEqual(tuple(l23.SUPPORTED_LAYERS), ("L2", "L3"))
        self.assertEqual(l23.DEFAULT_LAYER, "L2")
        self.assertEqual(l23.REMOTE_HOST, LINUX)
        self.assertEqual(l23.REMOTE_ARCH, "x86_64-linux")

    def test_parse_layer_accepts_l2_l3_only(self) -> None:
        self.assertEqual(l23.parse_layer("L2"), "L2")
        self.assertEqual(l23.parse_layer("L3"), "L3")
        for bad in ("L0", "L1", "L9", "all", "", None):
            with self.assertRaises(ValueError, msg=str(bad)):
                l23.parse_layer(bad)

    def test_shard_plan_is_deterministic_round_robin(self) -> None:
        names = ["p%d" % (i,) for i in range(7)]
        plan = l23.plan_shards(names, 3)
        self.assertEqual(plan, [["p0", "p3", "p6"], ["p1", "p4"], ["p2", "p5"]])
        self.assertEqual(l23.plan_shards(names, 3), plan)
        flat = sorted(n for shard in plan for n in shard)
        self.assertEqual(flat, sorted(names))

    def test_single_shard_owns_everything(self) -> None:
        names = ["a", "b", "c"]
        self.assertEqual(l23.plan_shards(names, 1), [names])
        self.assertEqual(len(l23.plan_shards(names, 5)), 5)

    def test_local_shard_argv_targets_requested_layer(self) -> None:
        for layer in ("L2", "L3"):
            argv = l23.local_matrix_argv(
                layer=layer, shard_k=2, nshards=4,
                variants=["stock", "temurin-jar"],
                out="/remote/x.json", jobs=4, timeout=600.0)
            self.assertIn("scripts/run_stackage_matrix.py", argv)
            self.assertIn("--layer", argv)
            self.assertEqual(argv[argv.index("--layer") + 1], layer)
            self.assertEqual(argv[argv.index("--shard") + 1], "2/4")
            self.assertIn("--all", argv)
            got = [argv[i + 1] for i, t in enumerate(argv) if t == "--variant"]
            self.assertEqual(got, ["stock", "temurin-jar"])

    def test_remote_shard_argv_routes_through_wrapper(self) -> None:
        self.assertIn("BatchMode=yes", list(rssh.SSH_KEEPALIVE_OPTS))
        tail = l23.local_matrix_argv(
            layer="L2", shard_k=1, nshards=2, variants=["stock"],
            out="/remote/x.json", jobs=2, timeout=60.0)
        cmd = l23.remote_shard_argv(LINUX, tail)
        self.assertTrue(cmd[0].endswith("scripts/remote_ssh.sh"))
        self.assertEqual(cmd[1], LINUX)
        self.assertIn("--layer", cmd)
        self.assertEqual(cmd[cmd.index("--layer") + 1], "L2")
        self.assertIn("scripts/run_stackage_matrix.py", cmd)

    def test_short_alias_normalizes_to_canonical_host(self) -> None:
        tail = ["python3", "scripts/run_stackage_matrix.py", "--check"]
        cmd = l23.remote_shard_argv("linux-9", tail)
        self.assertEqual(cmd[1], LINUX)

    def test_shard_remote_receipt_paths_carry_layer(self) -> None:
        self.assertIn("/l2-shard-1of2.json",
                      l23.shard_remote_receipt(LINUX, "L2", 1, 2))
        self.assertIn("/l3-shard-3of8.json",
                      l23.shard_remote_receipt(LINUX, "L3", 3, 8))
        self.assertTrue(
            l23.shard_remote_receipt(LINUX, "L2", 1, 2).startswith(
                "/build/jvm-ghc-stackage/"))

    def test_canonical_variant_keys_pass(self) -> None:
        self.assertEqual(l23.check_variant_keys(l23.canonical_variants()), [])
        self.assertEqual(l23.canonical_variants(), list(matrix.VARIANT_ORDER))
        self.assertEqual(l23.check_variant_keys(["stock", "graal-jar"]), [])

    def test_probe_digests_verify(self) -> None:
        self.assertEqual(l23.verify_probe_digests(_packages(["a", "b"])), [])
        name, version = "l2probe", "9.9"
        src, expected = matrix.probe_kernel_source(name, version)
        seed = int(hashlib.sha256(f"{name}-{version}".encode()).hexdigest()[:8],
                   16)
        self.assertIn(str(seed), src)
        self.assertEqual(
            expected, "probe:%d\n" % ((seed * 1103515245 + 12345) % 2147483648))

    def test_cell_digests_verify_and_skip_unexecuted(self) -> None:
        cells = {
            "a\0stock": _cell("a", "stock", "PASS"),
            "b\0stock": _cell("b", "stock", "FAIL"),
            "c\0stock": _cell("c", "stock", "PENDING"),
        }
        self.assertEqual(l23.verify_cell_digest_fidelity(cells), [])

    def test_merge_disjoint_receipts_is_additive(self) -> None:
        for layer in ("L2", "L3"):
            first = _receipt([_cell("a", "stock", layer=layer)], layer=layer)
            second = _receipt([_cell("b", "stock", layer=layer)], layer=layer)
            cells, summary = l23.merge_receipts(
                [first, second], expected_layer=layer)
            self.assertEqual(summary["cells_total"], 2)
            self.assertEqual(len(cells), 2)

    def test_merge_executed_record_outranks_pending(self) -> None:
        pending = _receipt([_cell("a", "stock", "PENDING")], shard="1/2")
        executed = _receipt([_cell("a", "stock", "PASS")], shard="2/2")
        cells, _ = l23.merge_receipts([pending, executed],
                                      expected_layer="L2")
        self.assertEqual(cells["a\0stock"]["status"], "PASS")

    def test_check_cli_ok_with_packages_file_both_layers(self) -> None:
        for layer in ("L2", "L3"):
            with tempfile.TemporaryDirectory() as tmp:
                pkg_file = _write_packages_file(tmp, ["alpha", "beta"])
                rc, out = _run_main(["--layer", layer, "--check",
                                     "--packages-file", pkg_file])
            self.assertEqual(rc, 0)
            self.assertIn("stackage-%s --check OK" % (layer.lower(),), out)
            self.assertIn("2 %s packages" % (layer,), out)

    def test_dry_run_prints_shard_remote_commands(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            pkg_file = _write_packages_file(tmp, ["a", "b", "c"])
            rc, out = _run_main(["--layer", "L2", "--dry-run", "--shards", "2",
                                 "--packages-file", pkg_file,
                                 "--receipt-dir", str(Path(tmp) / "r")])
        self.assertEqual(rc, 0)
        self.assertIn("shard 1/2", out)
        self.assertIn("shard 2/2", out)
        self.assertIn("remote_ssh.sh", out)
        self.assertIn("--layer L2", out)
        self.assertIn("3 L2 packages", out)

    def test_merge_receipts_cli_writes_gated_out(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            first = _receipt([_cell("a", "stock")])
            second = _receipt([_cell("b", "stock")])
            p1 = str(Path(tmp) / "s1.json")
            p2 = str(Path(tmp) / "s2.json")
            out = str(Path(tmp) / "merged.json")
            Path(p1).write_text(json.dumps(first), encoding="utf-8")
            Path(p2).write_text(json.dumps(second), encoding="utf-8")
            rc, msg = _run_main(["--layer", "L2", "--merge-receipts",
                                 p1, p2, "--out", out])
            self.assertEqual(rc, 0, msg)
            doc = json.loads(Path(out).read_text(encoding="utf-8"))
            self.assertEqual(doc["layer"], "L2")
            self.assertEqual(doc["shard"], "merged-l2")
            self.assertEqual(doc["remote_host"], LINUX)
            self.assertEqual(doc["remote_arch"], "x86_64-linux")
            self.assertEqual(len(doc["cells"]), 2)

    def test_execute_with_fake_runner_merges(self) -> None:
        calls: list[list[str]] = []

        def fake_runner(argv: list[str], timeout: float) -> int:
            calls.append(list(argv))
            if "--rsync" in argv:
                # Emulate the fetch-home step: materialize one synthetic
                # shard receipt at the local destination (last token).
                idx = len([c for c in calls if "--rsync" in c])
                pkg = "pkg%d" % (idx,)
                Path(argv[-1]).parent.mkdir(parents=True, exist_ok=True)
                Path(argv[-1]).write_text(
                    json.dumps(_receipt([_cell(pkg, "stock")],
                                        shard="%d/2" % (idx,))),
                    encoding="utf-8",
                )
            return 0

        with tempfile.TemporaryDirectory() as tmp:
            pkg_file = _write_packages_file(tmp, ["pkg1", "pkg2"])
            rdir = str(Path(tmp) / "receipts")
            out = str(Path(tmp) / "l2.json")
            rc, msg = _run_main(
                ["--layer", "L2", "--execute", "--shards", "2",
                 "--packages-file", pkg_file,
                 "--receipt-dir", rdir, "--out", out],
                runner=fake_runner,
            )
            self.assertEqual(rc, 0, msg)
            ssh_calls = [c for c in calls if "--rsync" not in c]
            rsync_calls = [c for c in calls if "--rsync" in c]
            self.assertEqual(len(ssh_calls), 2)
            self.assertEqual(len(rsync_calls), 2)
            self.assertIn("scripts/run_stackage_matrix.py", ssh_calls[0])
            self.assertIn("--layer", ssh_calls[0])
            doc = json.loads(Path(out).read_text(encoding="utf-8"))
            self.assertEqual(doc["layer"], "L2")
            self.assertEqual(len(doc["cells"]), 2)


class NegativeRefusal(unittest.TestCase):
    def test_bad_layer_cli_exits_2(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            pkg_file = _write_packages_file(tmp, ["a"])
            for bad in ("L0", "L1", "L9", "all"):
                rc, _ = _run_main(["--layer", bad, "--check",
                                   "--packages-file", pkg_file])
                self.assertEqual(rc, 2, bad)

    def test_unknown_and_duplicate_variant_keys_flagged(self) -> None:
        problems = l23.check_variant_keys(["stock", "bogus-variant"])
        self.assertTrue(any("bogus-variant" in p for p in problems))
        dupes = l23.check_variant_keys(["stock", "stock"])
        self.assertTrue(any("duplicate" in p for p in dupes))

    def test_matrix_parse_variants_rejects_unknown(self) -> None:
        with self.assertRaises(SystemExit):
            matrix.parse_variants(["bogus-variant"])

    def test_foreign_host_receipt_refused(self) -> None:
        doc = _receipt([_cell("a", "stock")], host=DARWIN,
                       arch="aarch64-darwin")
        problems = l23.check_receipt_provenance(doc, expected_layer="L2")
        self.assertTrue(any("foreign" in p for p in problems))
        with self.assertRaises(ValueError):
            l23.merge_receipts([doc], expected_layer="L2")

    def test_local_provenance_receipt_refused(self) -> None:
        doc = _receipt([_cell("a", "stock")], host=None, arch="aarch64-darwin")
        problems = l23.check_receipt_provenance(doc, expected_layer="L2")
        self.assertTrue(any("foreign" in p for p in problems))
        with self.assertRaises(ValueError):
            l23.merge_receipts([doc], expected_layer="L2")

    def test_stale_schema_tool_version_refused(self) -> None:
        stale_schema = _receipt([_cell("a", "stock")], schema=999)
        self.assertTrue(any("stale" in p for p in
                            l23.check_receipt_provenance(
                                stale_schema, expected_layer="L2")))
        stale_tool = _receipt([_cell("a", "stock")],
                              tool="run_stackage_conformance.py")
        self.assertTrue(any("foreign" in p for p in
                            l23.check_receipt_provenance(
                                stale_tool, expected_layer="L2")))
        stale_version = _receipt([_cell("a", "stock")], tool_version="0.0")
        self.assertTrue(any("stale" in p for p in
                            l23.check_receipt_provenance(
                                stale_version, expected_layer="L2")))
        for bad in (stale_schema, stale_tool, stale_version):
            with self.assertRaises(ValueError):
                l23.merge_receipts([bad], expected_layer="L2")

    def test_unknown_cell_variant_and_layer_refused(self) -> None:
        bad_variant = _receipt([_cell("a", "no-such-variant")],
                               variants=["no-such-variant"])
        self.assertTrue(l23.check_receipt_provenance(
            bad_variant, expected_layer="L2"))
        with self.assertRaises(ValueError):
            l23.merge_receipts([bad_variant], expected_layer="L2")
        bad_layer = _receipt([_cell("a", "stock", layer="L9")])
        self.assertTrue(any("layer" in p for p in
                            l23.check_receipt_provenance(
                                bad_layer, expected_layer="L2")))
        with self.assertRaises(ValueError):
            l23.merge_receipts([bad_layer], expected_layer="L2")

    def test_other_layer_cells_refused(self) -> None:
        # An L1 (or L0/L3) cell smuggled into an L2 merge is foreign.
        for foreign_layer in ("L0", "L1", "L3"):
            doc = _receipt([_cell("a", "stock", layer=foreign_layer)])
            problems = l23.check_receipt_provenance(doc, expected_layer="L2")
            self.assertTrue(any("foreign cell layer" in p for p in problems),
                            foreign_layer)
            with self.assertRaises(ValueError):
                l23.merge_receipts([doc], expected_layer="L2")
        # A top-level layer tag from another wave is refused as well.
        doc = _receipt([_cell("a", "stock", layer="L2")], layer="L3")
        self.assertTrue(any("layer" in p for p in
                            l23.check_receipt_provenance(
                                doc, expected_layer="L2")))
        with self.assertRaises(ValueError):
            l23.merge_receipts([doc], expected_layer="L2")

    def test_tampered_suite_stdout_digest_flagged(self) -> None:
        good = {"a\0stock": _cell("a", "stock", "PASS")}
        self.assertEqual(l23.verify_cell_digest_fidelity(good), [])
        evil = {"a\0stock": _cell("a", "stock", "PASS", digest="0" * 64)}
        problems = l23.verify_cell_digest_fidelity(evil)
        self.assertTrue(any("digest mismatch" in p for p in problems))
        with self.assertRaises(ValueError):
            l23.merge_receipts([_receipt([_cell("a", "stock", "PASS",
                                              digest="f" * 64)])],
                               expected_layer="L2")

    def test_bad_shard_counts_fail_closed(self) -> None:
        for bad in (0, -2, "two", None):
            with self.assertRaises(ValueError, msg=str(bad)):
                l23.parse_shard_count(bad)
        with self.assertRaises(ValueError):
            l23.plan_shards(["a"], 0)

    def test_unknown_remote_host_exits_2(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            pkg_file = _write_packages_file(tmp, ["a"])
            rc, _ = _run_main(["--layer", "L2", "--check",
                               "--packages-file", pkg_file,
                               "--remote-host", "bogus-host"])
            self.assertEqual(rc, 2)
            rc, _ = _run_main(["--layer", "L2", "--check",
                               "--packages-file", pkg_file,
                               "--remote-host", "10.0.0.34"])
            self.assertEqual(rc, 2)

    def test_remote_shard_argv_refuses_unknown_host(self) -> None:
        with self.assertRaises(ValueError):
            l23.remote_shard_argv("bogus-host", ["echo", "hi"])

    def test_malformed_packages_file_exits_2(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            bad = str(Path(tmp) / "bad.json")
            Path(bad).write_text('{"packages": [{"nope": 1}]}',
                                  encoding="utf-8")
            with self.assertRaises(SystemExit):
                l23.load_layer_packages(ROOT, "L2", bad)

    def test_merge_refusal_writes_no_out(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            foreign = _receipt([_cell("a", "stock")], host=DARWIN,
                               arch="aarch64-darwin")
            p1 = str(Path(tmp) / "s1.json")
            out = str(Path(tmp) / "merged.json")
            Path(p1).write_text(json.dumps(foreign), encoding="utf-8")
            rc, _ = _run_main(["--layer", "L2", "--merge-receipts",
                               p1, "--out", out])
            self.assertEqual(rc, 2)
            self.assertFalse(Path(out).exists())

    def test_empty_merge_refused(self) -> None:
        with self.assertRaises(ValueError):
            l23.merge_receipts([], expected_layer="L2")

    def test_non_object_receipt_refused(self) -> None:
        self.assertTrue(l23.check_receipt_provenance(["not", "a", "dict"],
                                                     expected_layer="L2"))
        with self.assertRaises(ValueError):
            l23.merge_receipts([["not", "a", "dict"]],  # type: ignore[list-item]
                               expected_layer="L2")


class RegressionL0L1Untouched(unittest.TestCase):
    def test_driver_defaults_pinned_to_l2_linux9(self) -> None:
        self.assertEqual(l23.DEFAULT_LAYER, "L2")
        self.assertEqual(l23.REMOTE_HOST, LINUX)
        self.assertEqual(l23.REMOTE_ARCH, "x86_64-linux")
        self.assertEqual(matrix.normalize_remote_host("linux-9"), LINUX)
        self.assertEqual(matrix.host_os_arch(LINUX), "x86_64-linux")
        self.assertEqual(matrix.default_remote_work(LINUX),
                         "/build/jvm-ghc-stackage")

    def test_layer_registry_counts_unchanged(self) -> None:
        self.assertEqual(matrix.STACKAGE_LAYERS["L0"]["target_count"], 71)
        self.assertEqual(matrix.STACKAGE_LAYERS["L1"]["target_count"], 300)
        self.assertEqual(matrix.STACKAGE_LAYERS["L2"]["target_count"], 1000)
        self.assertEqual(matrix.STACKAGE_LAYERS["L3"]["target_count"], 3500)
        self.assertEqual(tuple(matrix.LAYER_ORDER), ("L0", "L1", "L2", "L3"))
        for layer in ("L0", "L1", "L2", "L3"):
            self.assertEqual(matrix.parse_layer(layer), layer)

    def test_variant_toolchain_covers_canonical_keys(self) -> None:
        for key in matrix.VARIANT_TOOLCHAIN:
            self.assertIn(key, matrix.VARIANT_ORDER)
        for jar in matrix.JAR_VARIANTS:
            self.assertIn(jar, matrix.VARIANT_TOOLCHAIN)
        self.assertEqual(set(matrix.VARIANT_BACKEND),
                         set(matrix.VARIANT_TOOLCHAIN))

    def test_matrix_selection_contracts_untouched(self) -> None:
        smoke = [
            {"name": "a", "version": "1", "wave": 0, "layer": "L0",
             "profile": "p", "suites": []},
            {"name": "b", "version": "1", "wave": 0, "layer": "L2",
             "profile": "p", "suites": []},
        ]
        picked = matrix.select_packages(smoke, packages=None, waves=None,
                                        shard=None, layer="L2")
        self.assertEqual([p["name"] for p in picked], ["b"])
        self.assertEqual(matrix.parse_shard("1/4"), (1, 4))
        with self.assertRaises(SystemExit):
            matrix.parse_layer("L9")
        with self.assertRaises(SystemExit):
            matrix.select_packages(smoke, packages=None, waves=None,
                                   shard=None, layer="L9")

    def test_probe_kernel_determinism_unchanged(self) -> None:
        first = matrix.probe_kernel_source("lens", "5.3.8")
        second = matrix.probe_kernel_source("lens", "5.3.8")
        self.assertEqual(first, second)
        other = matrix.probe_kernel_source("lens", "5.3.7")
        self.assertNotEqual(first, other)

    def test_driver_pins_matrix_tool_identity(self) -> None:
        self.assertEqual(matrix.TOOL, "run_stackage_matrix.py")
        self.assertEqual(matrix.SCHEMA, 1)
        self.assertTrue(bool(matrix.TOOL_VERSION))


if __name__ == "__main__":
    unittest.main()
