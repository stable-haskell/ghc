#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the Stackage L1 offload driver (slot w255-16).

``scripts/run_stackage_l1_driver.py`` extends conformance beyond L0
(``71`` packages) to L1 by orchestrating
``scripts/run_stackage_matrix.py --layer L1`` across
``x86_64-linux-9`` via ``scripts/remote_ssh.sh`` (deterministic
round-robin shards + provenance-gated receipt merge), validating probe
digest fidelity, canonical variant keys (``compiler_variants.py``), and
fail-closed refusal of foreign/stale receipts.

(+) Positive: shard plans are deterministic round-robin mirrors of the
matrix sharding; shard argv carries ``--layer L1`` + ``--shard K/N``
and routes through ``remote_ssh.sh`` with the canonical host;
canonical variant keys pass; probe/cell digests verify; disjoint
receipts merge additively with executed-rank conflict wins;
``--dry-run``/``--check``/``--merge-receipts``/``--execute`` (fake
runner) all succeed hermetically.

(-) Negative: unknown/duplicate variant keys, foreign hosts/arches,
stale ``tool``/``schema``/``tool_version``, unknown cell variants,
non-canonical layers, tampered suite-stdout digests, bad shard counts,
unknown ``--remote-host`` values, and malformed package entries all
fail closed (problem lists / ``ValueError`` / exit 2) without writing
``--out``.

(regression): L0/matrix contracts are untouched (``VARIANT_ORDER``,
``VARIANT_TOOLCHAIN`` coverage, ``STACKAGE_LAYERS`` counts,
``parse_layer``/``parse_shard``/``select_packages`` semantics,
probe-kernel determinism); driver defaults stay pinned to
``L1``/``x86_64-linux-9``.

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

import run_stackage_l1_driver as l1
import run_stackage_matrix as matrix
from scripts import remote_ssh as rssh

LINUX = "x86_64-linux-9"
DARWIN = "aarch64-darwin-3.lan"


def _packages(names: list[str]) -> list[dict]:
    return [
        {"name": name, "version": "1.0.%d" % (i,), "layer": "L1"}
        for i, name in enumerate(names)
    ]


def _cell(pkg: str, variant: str, status: str = "PASS",
          layer: str = "L1", digest: str | None = None) -> dict:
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
        "profile": "l1-test",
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
             arch: str = "x86_64-linux", **over) -> dict:
    doc = {
        "schema": matrix.SCHEMA,
        "tool": matrix.TOOL,
        "tool_version": matrix.TOOL_VERSION,
        "shard": "1/2",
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
    path = str(Path(tmp) / "l1.json")
    Path(path).write_text(
        json.dumps([{"name": n, "version": "1.0.0"} for n in names]),
        encoding="utf-8",
    )
    return path


def _run_main(argv: list[str], **kw) -> tuple[int, str]:
    buf = io.StringIO()
    with redirect_stdout(buf):
        rc = l1.main(argv, **kw)
    return rc, buf.getvalue()


class PositiveL1Driver(unittest.TestCase):
    def test_shard_plan_is_deterministic_round_robin(self) -> None:
        names = ["p%d" % (i,) for i in range(7)]
        plan = l1.plan_shards(names, 3)
        self.assertEqual(plan, [["p0", "p3", "p6"], ["p1", "p4"], ["p2", "p5"]])
        self.assertEqual(l1.plan_shards(names, 3), plan)
        flat = sorted(n for shard in plan for n in shard)
        self.assertEqual(flat, sorted(names))

    def test_single_shard_owns_everything(self) -> None:
        names = ["a", "b", "c"]
        self.assertEqual(l1.plan_shards(names, 1), [names])
        self.assertEqual(len(l1.plan_shards(names, 5)), 5)

    def test_local_shard_argv_targets_l1(self) -> None:
        argv = l1.local_matrix_argv(
            shard_k=2, nshards=4, variants=["stock", "temurin-jar"],
            out="/remote/l1.json", jobs=4, timeout=600.0)
        self.assertIn("scripts/run_stackage_matrix.py", argv)
        self.assertIn("--layer", argv)
        self.assertEqual(argv[argv.index("--layer") + 1], "L1")
        self.assertEqual(argv[argv.index("--shard") + 1], "2/4")
        self.assertIn("--all", argv)
        # Canonical VARIANT_ORDER order is preserved in the argv slice.
        got = [argv[i + 1] for i, t in enumerate(argv) if t == "--variant"]
        self.assertEqual(got, ["stock", "temurin-jar"])

    def test_remote_shard_argv_routes_through_wrapper(self) -> None:
        self.assertIn("BatchMode=yes", list(rssh.SSH_KEEPALIVE_OPTS))
        tail = l1.local_matrix_argv(
            shard_k=1, nshards=2, variants=["stock"],
            out="/remote/x.json", jobs=2, timeout=60.0)
        cmd = l1.remote_shard_argv(LINUX, tail)
        self.assertTrue(cmd[0].endswith("scripts/remote_ssh.sh"))
        self.assertEqual(cmd[1], LINUX)
        self.assertIn("--layer", cmd)
        self.assertEqual(cmd[cmd.index("--layer") + 1], "L1")
        self.assertIn("scripts/run_stackage_matrix.py", cmd)

    def test_short_alias_normalizes_to_canonical_host(self) -> None:
        tail = ["python3", "scripts/run_stackage_matrix.py", "--check"]
        cmd = l1.remote_shard_argv("linux-9", tail)
        self.assertEqual(cmd[1], LINUX)

    def test_canonical_variant_keys_pass(self) -> None:
        self.assertEqual(l1.check_variant_keys(l1.canonical_variants()), [])
        self.assertEqual(l1.canonical_variants(), list(matrix.VARIANT_ORDER))
        self.assertEqual(l1.check_variant_keys(["stock", "graal-jar"]), [])

    def test_probe_digests_verify(self) -> None:
        self.assertEqual(l1.verify_probe_digests(_packages(["a", "b"])), [])
        name, version = "l1probe", "9.9"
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
        self.assertEqual(l1.verify_cell_digest_fidelity(cells), [])

    def test_merge_disjoint_receipts_is_additive(self) -> None:
        first = _receipt([_cell("a", "stock"), _cell("b", "stock")])
        second = _receipt([_cell("c", "stock"), _cell("d", "temurin-jar")])
        cells, summary = l1.merge_receipts([first, second])
        self.assertEqual(summary["cells_total"], 4)
        self.assertEqual(len(cells), 4)

    def test_merge_executed_record_outranks_pending(self) -> None:
        pending = _receipt([_cell("a", "stock", "PENDING")], shard="1/2")
        executed = _receipt([_cell("a", "stock", "PASS")], shard="2/2")
        cells, _ = l1.merge_receipts([pending, executed])
        self.assertEqual(cells["a\0stock"]["status"], "PASS")

    def test_check_cli_ok_with_packages_file(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            pkg_file = _write_packages_file(tmp, ["alpha", "beta"])
            rc, out = _run_main(["--check", "--packages-file", pkg_file])
        self.assertEqual(rc, 0)
        self.assertIn("stackage-l1 --check OK", out)
        self.assertIn("2 L1 packages", out)

    def test_dry_run_prints_shard_remote_commands(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            pkg_file = _write_packages_file(tmp, ["a", "b", "c"])
            rc, out = _run_main(["--dry-run", "--shards", "2",
                                 "--packages-file", pkg_file,
                                 "--receipt-dir", str(Path(tmp) / "r")])
        self.assertEqual(rc, 0)
        self.assertIn("shard 1/2", out)
        self.assertIn("shard 2/2", out)
        self.assertIn("remote_ssh.sh", out)
        self.assertIn("--layer L1", out)
        self.assertIn("3 L1 packages", out)

    def test_merge_receipts_cli_writes_gated_out(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            first = _receipt([_cell("a", "stock")])
            second = _receipt([_cell("b", "stock")])
            p1 = str(Path(tmp) / "s1.json")
            p2 = str(Path(tmp) / "s2.json")
            out = str(Path(tmp) / "merged.json")
            Path(p1).write_text(json.dumps(first), encoding="utf-8")
            Path(p2).write_text(json.dumps(second), encoding="utf-8")
            rc, msg = _run_main(["--merge-receipts", p1, p2, "--out", out])
            self.assertEqual(rc, 0, msg)
            doc = json.loads(Path(out).read_text(encoding="utf-8"))
            self.assertEqual(doc["layer"], "L1")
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
            out = str(Path(tmp) / "l1.json")
            rc, msg = _run_main(
                ["--execute", "--shards", "2", "--packages-file", pkg_file,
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
            self.assertEqual(len(doc["cells"]), 2)


class NegativeRefusal(unittest.TestCase):
    def test_unknown_and_duplicate_variant_keys_flagged(self) -> None:
        problems = l1.check_variant_keys(["stock", "bogus-variant"])
        self.assertTrue(any("bogus-variant" in p for p in problems))
        dupes = l1.check_variant_keys(["stock", "stock"])
        self.assertTrue(any("duplicate" in p for p in dupes))

    def test_matrix_parse_variants_rejects_unknown(self) -> None:
        with self.assertRaises(SystemExit):
            matrix.parse_variants(["bogus-variant"])

    def test_foreign_host_receipt_refused(self) -> None:
        doc = _receipt([_cell("a", "stock")], host=DARWIN,
                       arch="aarch64-darwin")
        problems = l1.check_receipt_provenance(doc)
        self.assertTrue(any("foreign" in p for p in problems))
        with self.assertRaises(ValueError):
            l1.merge_receipts([doc])

    def test_local_provenance_receipt_refused(self) -> None:
        doc = _receipt([_cell("a", "stock")], host=None, arch="aarch64-darwin")
        problems = l1.check_receipt_provenance(doc)
        self.assertTrue(any("foreign" in p for p in problems))
        with self.assertRaises(ValueError):
            l1.merge_receipts([doc])

    def test_stale_schema_tool_version_refused(self) -> None:
        stale_schema = _receipt([_cell("a", "stock")], schema=999)
        self.assertTrue(any("stale" in p for p in
                            l1.check_receipt_provenance(stale_schema)))
        stale_tool = _receipt([_cell("a", "stock")],
                              tool="run_stackage_conformance.py")
        self.assertTrue(any("foreign" in p for p in
                            l1.check_receipt_provenance(stale_tool)))
        stale_version = _receipt([_cell("a", "stock")], tool_version="0.0")
        self.assertTrue(any("stale" in p for p in
                            l1.check_receipt_provenance(stale_version)))
        for bad in (stale_schema, stale_tool, stale_version):
            with self.assertRaises(ValueError):
                l1.merge_receipts([bad])

    def test_unknown_cell_variant_and_layer_refused(self) -> None:
        bad_variant = _receipt([_cell("a", "no-such-variant")],
                               variants=["no-such-variant"])
        self.assertTrue(l1.check_receipt_provenance(bad_variant))
        with self.assertRaises(ValueError):
            l1.merge_receipts([bad_variant])
        bad_layer = _receipt([_cell("a", "stock", layer="L9")])
        self.assertTrue(any("layer" in p for p in
                            l1.check_receipt_provenance(bad_layer)))
        with self.assertRaises(ValueError):
            l1.merge_receipts([bad_layer])

    def test_tampered_suite_stdout_digest_flagged(self) -> None:
        good = {"a\0stock": _cell("a", "stock", "PASS")}
        self.assertEqual(l1.verify_cell_digest_fidelity(good), [])
        evil = {"a\0stock": _cell("a", "stock", "PASS", digest="0" * 64)}
        problems = l1.verify_cell_digest_fidelity(evil)
        self.assertTrue(any("digest mismatch" in p for p in problems))
        with self.assertRaises(ValueError):
            l1.merge_receipts([_receipt([_cell("a", "stock", "PASS",
                                              digest="f" * 64)])])

    def test_bad_shard_counts_fail_closed(self) -> None:
        for bad in (0, -2, "two", None):
            with self.assertRaises(ValueError, msg=str(bad)):
                l1.parse_shard_count(bad)
        with self.assertRaises(ValueError):
            l1.plan_shards(["a"], 0)

    def test_unknown_remote_host_exits_2(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            pkg_file = _write_packages_file(tmp, ["a"])
            rc, _ = _run_main(["--check", "--packages-file", pkg_file,
                               "--remote-host", "bogus-host"])
            self.assertEqual(rc, 2)
            rc, _ = _run_main(["--check", "--packages-file", pkg_file,
                               "--remote-host", "10.0.0.34"])
            self.assertEqual(rc, 2)

    def test_remote_shard_argv_refuses_unknown_host(self) -> None:
        with self.assertRaises(ValueError):
            l1.remote_shard_argv("bogus-host", ["echo", "hi"])

    def test_malformed_packages_file_exits_2(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            bad = str(Path(tmp) / "bad.json")
            Path(bad).write_text('{"packages": [{"nope": 1}]}',
                                  encoding="utf-8")
            with self.assertRaises(SystemExit):
                l1.load_l1_packages(ROOT, bad)

    def test_merge_refusal_writes_no_out(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            foreign = _receipt([_cell("a", "stock")], host=DARWIN,
                               arch="aarch64-darwin")
            p1 = str(Path(tmp) / "s1.json")
            out = str(Path(tmp) / "merged.json")
            Path(p1).write_text(json.dumps(foreign), encoding="utf-8")
            rc, _ = _run_main(["--merge-receipts", p1, "--out", out])
            self.assertEqual(rc, 2)
            self.assertFalse(Path(out).exists())

    def test_empty_merge_refused(self) -> None:
        with self.assertRaises(ValueError):
            l1.merge_receipts([])

    def test_non_object_receipt_refused(self) -> None:
        self.assertTrue(l1.check_receipt_provenance(["not", "a", "dict"]))
        with self.assertRaises(ValueError):
            l1.merge_receipts([["not", "a", "dict"]])  # type: ignore[list-item]


class RegressionL0Untouched(unittest.TestCase):
    def test_driver_defaults_pinned_to_l1_linux9(self) -> None:
        self.assertEqual(l1.LAYER, "L1")
        self.assertEqual(l1.REMOTE_HOST, LINUX)
        self.assertEqual(l1.REMOTE_ARCH, "x86_64-linux")
        self.assertEqual(matrix.normalize_remote_host("linux-9"), LINUX)
        self.assertEqual(matrix.host_os_arch(LINUX), "x86_64-linux")
        self.assertEqual(matrix.default_remote_work(LINUX),
                         "/build/jvm-ghc-stackage")

    def test_layer_registry_counts_unchanged(self) -> None:
        self.assertEqual(matrix.STACKAGE_LAYERS["L0"]["target_count"], 71)
        self.assertEqual(matrix.STACKAGE_LAYERS["L1"]["target_count"], 300)
        self.assertEqual(tuple(matrix.LAYER_ORDER), ("L0", "L1", "L2", "L3"))
        self.assertEqual(matrix.parse_layer("L1"), "L1")
        self.assertEqual(matrix.parse_layer("L0"), "L0")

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
            {"name": "b", "version": "1", "wave": 0, "layer": "L1",
             "profile": "p", "suites": []},
        ]
        picked = matrix.select_packages(smoke, packages=None, waves=None,
                                        shard=None, layer="L1")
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
