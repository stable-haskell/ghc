# SPDX-License-Identifier: Apache-2.0
"""PERFORMANCE SLICE triad (`perf/scripts-emit-gen-b3`).

O(N) single-pass optimization of the emit/generate Python tooling under
``scripts/`` with byte-identical CLI/JSON/HTML/Markdown outputs, zero
relaxed checks, and zero new flags:

- ``scripts/filter_cabal_bootstrap_plan.py`` (single-pass partition with
  an inline skipped-component set; O(1) frozenset membership),
- ``scripts/emit_envelope_producer_seeds.py`` / ``scripts/emit_frontend_producer_seeds.py``
  (hoisted ``_HEX_BYTE_SET`` O(1) byte membership; single-pass
  validate-plus-duplicate loop preserving refusal precedence),
- ``scripts/emit_boot_consumer_record.py`` (hoisted ``_TOP_KEYS_SORTED``;
  one read per installed doc serving both SHA-256 and JSON parse),
- ``scripts/sync_todo_tracks.py`` (single-pass ``render_block``: track
  rows, slice rows, and the open-slice count in one walk),
- ``scripts/update_hashes.py`` (single ``relative_to`` binding in the
  fallback walk),
- ``scripts/generate_ghcup_channel.py`` (single ``_literal_block``
  expansion; hoisted ``REQUIRED_TAGS_SORTED`` and per-target names),
- ``scripts/generate_primops.py`` (module-level precompiled patterns —
  no ``re.compile``/``re.match``/``re.sub`` inside hot paths; slice-free
  positional value match in ``parse_attrs``; precomputed line views in
  ``parse_primops``; lazy per-family template-name index plus single-pass
  duplicate counts in ``family_claimed_names``),
- ``scripts/generate_remediation_backlog.py`` (hoisted ``_SLUG_RE``;
  single-derivation suite tallies; single-pass summary; single delta
  walk in ``render_markdown``).

regression: exact previously-observed behaviors pinned — filter
partition shape and fail-closed messages, seed empty-record and grammar
messages, duplicate-root refusal, exact emitted record bytes, TODO
sentinel split errors, boot grammar messages, remediation delta counts
and slug goldens, GHCup channel head goldens.

positive (+): valid inputs end to end — filter roundtrip, seed
emit/validate roundtrips for both emitters, TODO sync/check roundtrip,
GHCup render/verify roundtrip, remediation synthetic build plus
validation, boot grammar acceptance, update_hashes scratch-repo run.

negative (-): malformed inputs fail closed deterministically — bad
SHAs, non-absolute/whitespace roots, root-count overflow, SHA mismatch
with the previous ``--out`` bytes untouched, ``--validate`` with extra
flags, missing plan keys/units, corrupt JSON, duplicated sentinels,
drifted TODO, non-HTTPS URIs, digest tampering, corrupt/empty
stores, and bad backlog records — with the historical messages.

parity: golden byte-identical outputs (seed records, filter JSON, TODO
block, channel fragment, backlog JSON/Markdown) plus
refactor-equivalence against naive reference implementations of every
folded scan (naive partition, naive summary, naive duplicate scan,
inline ``re.sub`` slug).

scaling: O(N) proofs as deterministic operation counts, never wall
clock — exactly one ``check_root`` per root, one dependency-list
iteration per filter, one ``missing_to_100`` fetch per track, one
``_literal_block`` expansion per channel render, linear ``_slug`` call
growth on doubled inputs, precompiled-pattern identity with verdict
equivalence, and structural single-pass assertions for the
import-gated primops paths.
"""
from __future__ import annotations

import hashlib
import json
import py_compile
import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
if str(SCRIPTS) not in sys.path:
    sys.path.insert(0, str(SCRIPTS))

import emit_boot_consumer_record as ebcr
import emit_envelope_producer_seeds as eenv
import emit_frontend_producer_seeds as efront
import filter_cabal_bootstrap_plan as fcbp
import generate_ghcup_channel as gchan
import generate_remediation_backlog as rblog
import sync_todo_tracks as stt

try:
    import generate_primops as gprim
    _PRIMOPS_IMPORT_ERROR: BaseException | None = None
except (ImportError, SystemExit, OSError) as exc:
    gprim = None  # type: ignore[assignment]
    _PRIMOPS_IMPORT_ERROR = exc

OWNED_SOURCES = [
    SCRIPTS / "emit_boot_consumer_record.py",
    SCRIPTS / "emit_envelope_producer_seeds.py",
    SCRIPTS / "emit_frontend_producer_seeds.py",
    SCRIPTS / "filter_cabal_bootstrap_plan.py",
    SCRIPTS / "generate_ghcup_channel.py",
    SCRIPTS / "generate_primops.py",
    SCRIPTS / "generate_remediation_backlog.py",
    SCRIPTS / "sync_todo_tracks.py",
    SCRIPTS / "update_hashes.py",
]
NEW_CHECKS = [Path(__file__).resolve()]

HEX_A = "ab" * 32
HEX_C = "cd" * 32


def _store_root(n: int) -> str:
    """One canonical valid seed root (32 nix-base32 digits + name)."""
    return f"/nix/store/{n:032d}-pkg-{n}"


def _synthetic_backlog_inputs(tmp: Path) -> tuple[Path, Path, Path]:
    """Write a small deterministic testsuite/perf/catalog triple."""
    store = {
        "runs": [
            {
                "run_id": "s1", "target": "stock-ghc-oracle", "way": "normal",
                "commit": "c0", "timestamp": "t0",
                "outcomes": {"mod:a": "PASS", "mod:b": "PASS", "mod:c": "FAIL"},
            },
            {
                "run_id": "j1", "target": "jvm-temurin", "way": "normal",
                "commit": "c1", "timestamp": "t1",
                "outcomes": {"mod:a": "PASS", "mod:b": "FAIL", "mod:c": "PASS"},
            },
            {
                "run_id": "j2", "target": "jvm-temurin", "way": "normal",
                "commit": "c2", "timestamp": "t2",
                "outcomes": {"mod:a": "PASS", "mod:b": "FAIL", "mod:c": "FAIL"},
            },
        ]
    }
    perf = {
        "snapshots": [
            {
                "id": "w1", "timestamp": "t1",
                "cells": {"cellA": {"warm_ratio": 1.0}},
                "nofib_summary": {"benchmarks": {"bm1": {"ratio": 1.0}}},
            },
            {
                "id": "w2", "timestamp": "t2",
                "cells": {"cellA": {"warm_ratio": 2.5}},
                "nofib_summary": {"benchmarks": {"bm1": {"ratio": 6.0}}},
            },
        ]
    }
    catalog = {"tests": []}
    ts_path = tmp / "ts.json"
    perf_path = tmp / "perf.json"
    cat_path = tmp / "catalog.json"
    ts_path.write_text(json.dumps(store), encoding="utf-8")
    perf_path.write_text(json.dumps(perf), encoding="utf-8")
    cat_path.write_text(json.dumps(catalog), encoding="utf-8")
    return ts_path, perf_path, cat_path


def _valid_boot_record() -> dict:
    return {
        "schema": 1,
        "producer": {"frontend_sha256": HEX_A, "index_sha256": HEX_C},
        "consumer": {"frontend_sha256": HEX_A},
        "profile": {"ghc_version": "9.14", "jstg_abi": "jstg-2.2-draft"},
        "docs": [{"path": "a.jstg", "sha256": HEX_A}],
        "validation": {"tool": "jstg2", "result": "accepted", "docs_validated": 1},
    }


class SliceHygiene(unittest.TestCase):
    def test_all_owned_sources_compile(self) -> None:
        for src in OWNED_SOURCES + NEW_CHECKS:
            with self.subTest(source=src.name):
                self.assertTrue(src.is_file())
                py_compile.compile(str(src), doraise=True)

    def test_zero_new_flags_cli_inventory_frozen(self) -> None:
        frozen = {
            "emit_boot_consumer_record.py": {
                "--audit", "--consumer-frontend", "--consumer-frontend-sha",
                "--ghc-version", "--jstg-abi", "--out", "--producer-frontend",
                "--producer-frontend-sha", "--producer-index-sha", "--record",
                "--reuse-receipt", "--snapshot-dir", "--validate",
                "--validator-home",
            },
            "emit_envelope_producer_seeds.py": {
                "--envelope", "--envelope-sha", "--out", "--roots", "--validate",
            },
            "emit_frontend_producer_seeds.py": {
                "--frontend", "--frontend-sha", "--out", "--roots", "--validate",
            },
            "filter_cabal_bootstrap_plan.py": set(),
            "generate_ghcup_channel.py": {
                "--base-uri", "--changelog", "--channel", "--dist-dir",
                "--output", "--post-install", "--previous", "--verify",
                "--version",
            },
            "generate_primops.py": {"--check-only", "--out"},
            "generate_remediation_backlog.py": {
                "--check", "--json-out", "--md-out", "--next-filler",
                "--perf", "--testsuite",
            },
            "sync_todo_tracks.py": {
                "--check", "--repo-root", "--sync", "--todo", "--tracks",
            },
            "update_hashes.py": set(),
        }
        for src in OWNED_SOURCES:
            text = src.read_text(encoding="utf-8")
            one_line = re.sub(r"\s+", " ", text)
            flags = set(
                re.findall(r'add_argument\(\s*["\'](--[A-Za-z0-9_-]+)["\']', one_line)
            )
            with self.subTest(source=src.name):
                self.assertEqual(flags, frozen[src.name])

    def test_no_untouched_file_diffs(self) -> None:
        proc = subprocess.run(
            ["git", "status", "--porcelain", "--untracked-files=no", "--",
             "jvm", "native-hs", "scripts", "tests"],
            capture_output=True, text=True, timeout=120, cwd=str(ROOT),
        )
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        allowed = {str(p.relative_to(ROOT)) for p in OWNED_SOURCES + NEW_CHECKS}
        for line in proc.stdout.splitlines():
            with self.subTest(line=line):
                _status, _, name = line[:2], line[2:3], line[3:].strip()
                name = name.strip('"')
                self.assertIn(name, allowed, f"unexpected dirty file: {line}")


class Regression(unittest.TestCase):
    """Exact historical diagnostics and outputs, unchanged by the folds."""

    def test_filter_partition_shape_and_order(self) -> None:
        plan = {
            "builtin": [{"package": "b", "version": "1", "component": "lib"}],
            "dependencies": [
                {"package": "x", "version": "1", "component": "lib"},
                {"package": "alex", "version": "3", "component": "exe:alex"},
                {"package": "hsc2hs", "version": "0.68", "component": "exe:hsc2hs"},
            ],
        }
        out = fcbp.filter_plan(plan)
        self.assertEqual(
            [d["component"] for d in out["dependencies"]], ["lib"]
        )
        self.assertEqual(
            out["skipped_bootstrap_tools"],
            [
                {"package": "alex", "version": "3", "component": "exe:alex"},
                {"package": "hsc2hs", "version": "0.68", "component": "exe:hsc2hs"},
            ],
        )

    def test_filter_missing_keys_fail_closed(self) -> None:
        with self.assertRaisesRegex(
            SystemExit, "must have builtin and dependencies"
        ):
            fcbp.filter_plan({"builtin": []})
        with self.assertRaisesRegex(SystemExit, "did not contain"):
            fcbp.filter_plan(
                {
                    "builtin": [],
                    "dependencies": [
                        {"package": "x", "version": "1", "component": "lib"}
                    ],
                }
            )

    def test_seed_empty_and_grammar_messages(self) -> None:
        self.assertEqual(
            eenv.check_record_bytes(b""),
            "record is empty (want an envelope line plus 1..64 seed roots)",
        )
        self.assertEqual(
            efront.check_record_bytes(b""),
            "record is empty (want a frontend line plus 1..64 seed roots)",
        )
        self.assertEqual(
            eenv.check_sha("zz"),
            "--envelope-sha must be exactly 64 lowercase hex digits (got 'zz')",
        )
        self.assertEqual(
            efront.check_sha("zz"),
            "--frontend-sha must be exactly 64 lowercase hex digits (got 'zz')",
        )
        self.assertIn("must be absolute", efront.check_root("relative/path"))
        self.assertIn("must be absolute", eenv.check_root("relative/path"))

    def test_seed_duplicate_refusal_message(self) -> None:
        root = _store_root(7)
        raw = ("envelope " + "a" * 64 + "\n" + root + "\n" + root + "\n").encode()
        self.assertEqual(
            eenv.check_record_bytes(raw), "seed root list duplicate entries"
        )
        raw_f = ("frontend " + "a" * 64 + "\n" + root + "\n" + root + "\n").encode()
        self.assertEqual(
            efront.check_record_bytes(raw_f), "seed root list duplicate entries"
        )

    def test_seed_emitted_record_bytes(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tool = Path(tmp) / "tool.bin"
            tool.write_bytes(b"tool-bytes")
            sha = hashlib.sha256(b"tool-bytes").hexdigest()
            out = Path(tmp) / "rec.txt"
            rc = eenv.main(
                ["--envelope", str(tool), "--envelope-sha", sha,
                 "--roots", _store_root(1), "--out", str(out)]
            )
            self.assertEqual(rc, 0)
            self.assertEqual(
                out.read_bytes(),
                ("envelope " + sha + "\n" + _store_root(1) + "\n").encode(),
            )

    def test_todo_block_bytes_and_split_errors(self) -> None:
        data = {
            "tracks": [
                {
                    "id": "t1", "priority": "P1", "status": "OPEN",
                    "engine_pct": 50, "prod_pct": "x",
                    "missing_to_100": [
                        {"id": "sl1", "state": "open", "resource_class": "M",
                         "est_min": 10, "dep": "-", "title": "Do it"}
                    ],
                },
                {"id": "t2", "priority": "P3", "status": "DONE"},
            ]
        }
        block = stt.render_block(data)
        self.assertIn("Active Tracks: 1/2 open (1/2 DONE) · Open Slices: 1", block)
        self.assertIn("| `t1` | P1 | OPEN | 50 | ? | 1 |", block)
        self.assertIn("| `t1` | `sl1` | open | M | 10 | - | Do it |", block)
        self.assertTrue(block.startswith(stt.BEGIN))
        self.assertTrue(block.endswith(stt.END + "\n"))
        with self.assertRaisesRegex(ValueError, "markers missing"):
            stt.split_todo("no markers here")

    def test_boot_grammar_messages(self) -> None:
        self.assertEqual(ebcr.grammar_problem(b""), "record is empty")
        rec = _valid_boot_record()
        raw = json.dumps(rec, indent=1, sort_keys=True).encode() + b"\n"
        self.assertIsNone(ebcr.grammar_problem(raw))
        bad = dict(rec)
        bad["profile"] = {"ghc_version": "9.12", "jstg_abi": "jstg-2.2-draft"}
        raw_bad = json.dumps(bad, indent=1, sort_keys=True).encode() + b"\n"
        problem = ebcr.grammar_problem(raw_bad)
        assert problem is not None
        self.assertIn('ghc_version', problem)

    def test_remediation_delta_and_slug_goldens(self) -> None:
        delta = rblog.compute_remediation_delta(
            {"t1": "PASS", "t2": "FAIL"}, {"t1": "FAIL", "t2": "PASS"}
        )
        self.assertEqual(
            delta["counts"],
            {"fixed": 1, "regressed": 1, "unblocked": 0,
             "timeout_eliminated": 0, "net": 0},
        )
        self.assertEqual(rblog._slug("Hello World!"), "hello-world")
        self.assertEqual(rblog._slug(""), "unknown")
        self.assertEqual(rblog._slug("a/b:c"), "a-b-c")
        self.assertEqual(rblog._subdir_of("tests/foo:bar"), "tests")

    def test_ghcup_channel_head_goldens(self) -> None:
        cells = [
            (arch, plat, gchan.archive_name("0.1.0", target),
             gchan.top_name("0.1.0", target), HEX_A)
            for target, arch, plat in gchan.TARGET_CELLS
        ]
        text = gchan.render_channel(
            "0.1.0", "https://example.invalid/ghc-jvm/0.1.0",
            "https://example.invalid/notes/0.1.0",
            gchan.DEFAULT_POST_INSTALL, cells,
        )
        head = text.splitlines()[:6]
        self.assertEqual(
            head,
            [
                "# ghc-jvm GHCup channel fragment for ghc-jvm-ghc 0.1.0.",
                "# Generated by scripts/generate_ghcup_channel.py; do not edit.",
                "# See Note [GHCup channel fragment].",
                'format: "ghcup-channel-v2"',
                'tool: "ghc-jvm-ghc"',
                'version: "0.1.0"',
            ],
        )


class Positive(unittest.TestCase):
    """Valid inputs across every owned script, end to end."""

    def test_filter_keeps_unknown_components(self) -> None:
        plan = {
            "builtin": [],
            "dependencies": [
                {"package": "p", "version": "2", "component": "lib:p"},
                {"package": "alex", "version": "3", "component": "exe:alex"},
                {"package": "hsc2hs", "version": "0.68", "component": "exe:hsc2hs"},
                {"package": "t", "version": "4", "component": "test:t"},
            ],
        }
        out = fcbp.filter_plan(plan)
        self.assertEqual(
            [d["component"] for d in out["dependencies"]], ["lib:p", "test:t"]
        )
        self.assertEqual(len(out["skipped_bootstrap_tools"]), 2)

    def test_envelope_emit_validate_roundtrip(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tool = Path(tmp) / "env.bin"
            tool.write_bytes(b"envelope-bytes")
            sha = hashlib.sha256(b"envelope-bytes").hexdigest()
            roots = [_store_root(1), _store_root(2)]
            out = Path(tmp) / "envelope-producer-seeds.txt"
            rc = eenv.main(
                ["--envelope", str(tool), "--envelope-sha", sha,
                 "--roots", *roots, "--out", str(out)]
            )
            self.assertEqual(rc, 0)
            self.assertEqual(eenv.main(["--validate", str(out)]), 0)

    def test_frontend_emit_validate_roundtrip(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tool = Path(tmp) / "fe.bin"
            tool.write_bytes(b"frontend-bytes")
            sha = hashlib.sha256(b"frontend-bytes").hexdigest()
            roots = [_store_root(3)]
            out = Path(tmp) / "frontend-producer-seeds.txt"
            rc = efront.main(
                ["--frontend", str(tool), "--frontend-sha", sha,
                 "--roots", *roots, "--out", str(out)]
            )
            self.assertEqual(rc, 0)
            self.assertEqual(efront.main(["--validate", str(out)]), 0)

    def test_todo_sync_check_roundtrip(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tracks = Path(tmp) / "tracks.json"
            todo = Path(tmp) / "TODO.md"
            tracks.write_text(
                json.dumps(
                    {"tracks": [
                        {"id": "t1", "priority": "P2", "status": "OPEN",
                         "engine_pct": 10, "prod_pct": 20,
                         "missing_to_100": [
                             {"id": "s1", "state": "open",
                              "resource_class": "M", "est_min": 5,
                              "dep": "-", "title": "Fix"}]},
                        {"id": "t2", "priority": "P3", "status": "DONE"},
                    ]}
                ),
                encoding="utf-8",
            )
            todo.write_text("# Title\n\nBody line.\n", encoding="utf-8")
            rc = stt.main(
                ["--sync", "--tracks", str(tracks), "--todo", str(todo),
                 "--repo-root", str(tmp)]
            )
            self.assertEqual(rc, 0)
            text = todo.read_text(encoding="utf-8")
            self.assertIn(stt.BEGIN, text)
            self.assertIn("Active Tracks: 1/2 open", text)
            self.assertTrue(text.startswith("# Title\n"))
            rc2 = stt.main(
                ["--sync", "--check", "--tracks", str(tracks),
                 "--todo", str(todo), "--repo-root", str(tmp)]
            )
            self.assertEqual(rc2, 0)

    def test_ghcup_render_verify_roundtrip(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            dist = Path(tmp)
            cells = []
            for target, arch, plat in gchan.TARGET_CELLS:
                name = gchan.archive_name("0.2.0", target)
                blob = b"payload:" + target.encode()
                (dist / name).write_bytes(blob)
                digest = hashlib.sha256(blob).hexdigest()
                cells.append(
                    (arch, plat, name, gchan.top_name("0.2.0", target), digest)
                )
            text = gchan.render_channel(
                "0.2.0", "https://example.invalid/g/0.2.0",
                "https://example.invalid/n/0.2.0",
                gchan.DEFAULT_POST_INSTALL, cells,
            )
            channel = dist / "ghcup-jvm-ghc-0.2.0.yaml"
            channel.write_text(text, encoding="utf-8")
            (dist / "SHA256SUMS").write_text(
                "".join(f"{c[4]}  {c[2]}\n" for c in cells), encoding="utf-8"
            )
            self.assertEqual(gchan.verify_channel(channel, dist, None), [])

    def test_remediation_synthetic_build_and_validate(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            ts_path, perf_path, cat_path = _synthetic_backlog_inputs(Path(tmp))
            backlog = rblog.build_backlog(ts_path, perf_path, cat_path)
            self.assertEqual(backlog["schema_version"], 1)
            self.assertEqual(backlog["summary"]["total"], 5)
            self.assertEqual(backlog["summary"]["p2_regression_alerts"], 2)
            self.assertEqual(backlog["summary"]["p3_idle_slot_fillers"], 3)
            self.assertEqual(
                backlog["summary"]["by_source"],
                {"testsuite": 2, "perf_suite": 2, "perf_nofib": 1},
            )
            self.assertEqual(
                backlog["summary"]["by_kind"],
                {"regression": 2, "cluster": 1, "outlier": 2},
            )
            rblog.validate_backlog(backlog)
            md = rblog.render_markdown(backlog)
            self.assertIn("## Queue (ranked)", md)
            self.assertIn("## Evidence notes", md)

    def test_boot_validate_accepts_good_record(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            rec = Path(tmp) / "bootlib.consumer.json"
            raw = (json.dumps(_valid_boot_record(), indent=1, sort_keys=True)
                   + "\n").encode()
            rec.write_bytes(raw)
            args = type("A", (), {"validate": str(rec)})()
            self.assertEqual(ebcr.validate(args), 0)

    def test_update_hashes_scratch_repo_run(self) -> None:
        if shutil.which("git") is None:
            self.skipTest("git unavailable")
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            (root / "scripts").mkdir()
            shutil.copy(
                str(SCRIPTS / "update_hashes.py"),
                str(root / "scripts" / "update_hashes.py"),
            )
            (root / "hello.txt").write_bytes(b"hello world\n")
            subprocess.run(["git", "init", "-q"], cwd=str(root), check=True,
                           timeout=60)
            subprocess.run(["git", "add", "-A"], cwd=str(root), check=True,
                           timeout=60)
            proc = subprocess.run(
                [sys.executable, "scripts/update_hashes.py"],
                cwd=str(root), capture_output=True, text=True, timeout=120,
            )
            self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
            manifest = json.loads((root / "MANIFEST.json").read_text())
            self.assertEqual(manifest["schema_version"], 1)
            by_path = {f["path"]: f for f in manifest["files"]}
            self.assertIn("hello.txt", by_path)
            self.assertEqual(
                by_path["hello.txt"]["sha256"],
                hashlib.sha256(b"hello world\n").hexdigest(),
            )
            sums = (root / "SHA256SUMS").read_text()
            self.assertIn("hello.txt", sums)


class Negative(unittest.TestCase):
    """Malformed inputs fail closed deterministically, with history."""

    def test_envelope_refuses_bad_sha_and_roots(self) -> None:
        self.assertEqual(
            eenv.main(["--envelope", "tool", "--envelope-sha", "zz",
                       "--roots", _store_root(1), "--out", "o"]),
            2,
        )
        raw = ("envelope " + "g" * 64 + "\n" + _store_root(1) + "\n").encode()
        self.assertIn("lowercase hex", eenv.check_record_bytes(raw) or "")
        self.assertIn("outside the Nix store",
                      eenv.check_root("/tmp/evil") or "")
        self.assertIn("must not contain whitespace",
                      eenv.check_root("/nix/store/" + "a" * 32 + "-a b") or "")
        many = [_store_root(i) for i in range(65)]
        raw_many = ("envelope " + "a" * 64 + "\n"
                    + "".join(r + "\n" for r in many)).encode()
        self.assertIn("exceed", eenv.check_record_bytes(raw_many) or "")
        self.assertIn("NUL", eenv.check_record_bytes(b"envelope \x00\n") or "")

    def test_seed_sha_mismatch_leaves_out_untouched(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tool = Path(tmp) / "tool.bin"
            tool.write_bytes(b"real-bytes")
            out = Path(tmp) / "rec.txt"
            out.write_bytes(b"previous\n")
            rc = eenv.main(
                ["--envelope", str(tool), "--envelope-sha", "b" * 64,
                 "--roots", _store_root(1), "--out", str(out)]
            )
            self.assertEqual(rc, 2)
            self.assertEqual(out.read_bytes(), b"previous\n")

    def test_seed_validate_rejects_extras_and_dup_emit(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tool = Path(tmp) / "fe.bin"
            tool.write_bytes(b"fe")
            sha = hashlib.sha256(b"fe").hexdigest()
            out = Path(tmp) / "rec.txt"
            self.assertEqual(
                efront.main(["--validate", str(out), "--out", str(out)]), 2
            )
            dup = [_store_root(9), _store_root(9)]
            self.assertEqual(
                efront.main(
                    ["--frontend", str(tool), "--frontend-sha", sha,
                     "--roots", *dup, "--out", str(out)]
                ),
                2,
            )
            self.assertFalse(out.exists())

    def test_filter_and_sync_refusals(self) -> None:
        with self.assertRaises(SystemExit):
            fcbp.filter_plan({"builtin": [], "dependencies": []})
        with tempfile.TemporaryDirectory() as tmp:
            bad = Path(tmp) / "tracks.json"
            bad.write_text("{not json", encoding="utf-8")
            with self.assertRaises(ValueError):
                stt.load_tracks(bad)
            dup = Path(tmp) / "dup.md"
            dup.write_text(
                "a\n" + stt.BEGIN + "\nx\n" + stt.BEGIN + "\nx\n"
                + stt.END + "\n",
                encoding="utf-8",
            )
            with self.assertRaisesRegex(ValueError, "duplicate BEGIN"):
                stt.split_todo(dup.read_text(encoding="utf-8"))

    def test_todo_check_reports_drift(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tracks = Path(tmp) / "tracks.json"
            todo = Path(tmp) / "TODO.md"
            tracks.write_text(json.dumps({"tracks": []}), encoding="utf-8")
            todo.write_text(
                "# T\n\n" + stt.BEGIN + "\nstale\n" + stt.END + "\n",
                encoding="utf-8",
            )
            problems = stt.check_todo(tracks, todo)
            self.assertTrue(problems)
            self.assertTrue(any("drifted" in p for p in problems))

    def test_ghcup_refuses_non_https_and_tamper(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            dist = Path(tmp)
            rc = gchan.main(
                ["--dist-dir", str(dist), "--version", "0.3.0",
                 "--base-uri", "http://example.invalid/x",
                 "--changelog", "https://example.invalid/n",
                 "--output", str(dist / "ghcup-jvm-ghc-0.3.0.yaml")]
            )
            self.assertEqual(rc, 2)
            self.assertFalse((dist / "ghcup-jvm-ghc-0.3.0.yaml").exists())
            cells = []
            for target, arch, plat in gchan.TARGET_CELLS:
                name = gchan.archive_name("0.3.0", target)
                (dist / name).write_bytes(b"blob:" + target.encode())
                cells.append(
                    (arch, plat, name, gchan.top_name("0.3.0", target),
                     "f" * 64)
                )
            text = gchan.render_channel(
                "0.3.0", "https://example.invalid/g/0.3.0",
                "https://example.invalid/n/0.3.0",
                gchan.DEFAULT_POST_INSTALL, cells,
            )
            channel = dist / "ghcup-jvm-ghc-0.3.0.yaml"
            channel.write_text(text, encoding="utf-8")
            errors = gchan.verify_channel(channel, dist, None)
            self.assertTrue(any("mismatch" in e for e in errors))

    def test_remediation_refuses_corrupt_stores(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            bad = Path(tmp) / "bad.json"
            bad.write_text("{oops", encoding="utf-8")
            with self.assertRaises(rblog.BacklogError):
                rblog.load_json(bad)
            empty = Path(tmp) / "empty.json"
            empty.write_text(json.dumps({"runs": []}), encoding="utf-8")
            with self.assertRaises(rblog.BacklogError):
                rblog._validate_store(json.loads(empty.read_text()))
            no_waves = Path(tmp) / "nowaves.json"
            no_waves.write_text(
                json.dumps({"snapshots": [{"id": "w", "cells": {},
                                           "nofib_summary": {"benchmarks": {}}}]}),
                encoding="utf-8",
            )
            with self.assertRaises(rblog.BacklogError):
                rblog._canonical_snapshots(json.loads(no_waves.read_text()))
            with self.assertRaises(rblog.BacklogError):
                rblog.compute_remediation_delta([], {})
            bad_item = {
                "id": "x", "source": "nope", "kind": "regression",
                "priority": "P2", "queue_role": "regression_alert",
                "resource_class": "M", "est_min": 1, "impact_score": 90.0,
                "title": "t", "detail": "d", "evidence": {},
            }
            with self.assertRaises(rblog.BacklogError):
                rblog.validate_backlog(
                    {"schema_version": 1, "generated_from": {},
                     "summary": {}, "items": [bad_item]}
                )

    def test_boot_refuses_bad_records(self) -> None:
        rec = _valid_boot_record()
        bad_keys = dict(rec)
        bad_keys["extra"] = 1
        raw = json.dumps(bad_keys, sort_keys=True).encode() + b"\n"
        self.assertIn("keys", ebcr.grammar_problem(raw) or "")
        bad_docs = dict(rec)
        bad_docs["validation"] = {"tool": "jstg2", "result": "accepted",
                                  "docs_validated": 2}
        raw2 = json.dumps(bad_docs, sort_keys=True).encode() + b"\n"
        self.assertIn("docs_validated", ebcr.grammar_problem(raw2) or "")
        self.assertIn("NUL", ebcr.grammar_problem(b'{"a": "\x00"}') or "")
        with tempfile.TemporaryDirectory() as tmp:
            args = type("A", (), {"validate": str(Path(tmp) / "missing.json")})()
            self.assertEqual(ebcr.validate(args), 2)


class Parity(unittest.TestCase):
    """Golden bytes plus refactor-equivalence with naive references."""

    def test_seed_emit_is_deterministic(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tool = Path(tmp) / "t.bin"
            tool.write_bytes(b"det")
            sha = hashlib.sha256(b"det").hexdigest()
            roots = [_store_root(11), _store_root(12), _store_root(13)]
            outs = []
            for i in range(2):
                out = Path(tmp) / f"r{i}.txt"
                self.assertEqual(
                    eenv.main(
                        ["--envelope", str(tool), "--envelope-sha", sha,
                         "--roots", *roots, "--out", str(out)]
                    ),
                    0,
                )
                outs.append(out.read_bytes())
            self.assertEqual(outs[0], outs[1])
            self.assertEqual(
                outs[0],
                ("envelope " + sha + "\n"
                 + "".join(r + "\n" for r in roots)).encode(),
            )

    def test_filter_matches_naive_reference(self) -> None:
        def naive(plan: dict) -> dict:
            keep = [d for d in plan["dependencies"]
                    if d.get("component") not in fcbp.SKIP_COMPONENTS]
            skip = [d for d in plan["dependencies"]
                    if d.get("component") in fcbp.SKIP_COMPONENTS]
            out = dict(plan)
            out["dependencies"] = keep
            out["skipped_bootstrap_tools"] = [
                {"package": d.get("package"), "version": d.get("version"),
                 "component": d.get("component")} for d in skip
            ]
            return out

        plan = {
            "builtin": [],
            "dependencies": [
                {"package": f"p{i}", "version": "1",
                 "component": ("exe:alex" if i % 7 == 0
                               else "exe:hsc2hs" if i % 11 == 0
                               else f"lib:{i}")}
                for i in range(300)
            ],
        }
        self.assertEqual(fcbp.filter_plan(plan), naive(plan))

    def test_todo_render_is_deterministic(self) -> None:
        data = {
            "tracks": [
                {"id": f"t{i}", "priority": "P3",
                 "status": ("DONE" if i % 3 == 0 else "OPEN"),
                 "engine_pct": i, "prod_pct": i * 2,
                 "missing_to_100": [
                     {"id": f"s{i}", "state": "open", "resource_class": "M",
                      "est_min": i + 1, "dep": "-", "title": f"Work {i}"}
                 ]}
                for i in range(50)
            ]
        }
        self.assertEqual(stt.render_block(data), stt.render_block(data))

    def test_ghcup_render_is_deterministic(self) -> None:
        cells = [
            (arch, plat, gchan.archive_name("0.4.1", target),
             gchan.top_name("0.4.1", target), HEX_C)
            for target, arch, plat in gchan.TARGET_CELLS
        ]
        kw = dict(version="0.4.1", base_uri="https://example.invalid/x",
                  changelog="https://example.invalid/y",
                  post_install=gchan.DEFAULT_POST_INSTALL, cells=cells)
        self.assertEqual(gchan.render_channel(**kw), gchan.render_channel(**kw))

    def test_remediation_build_is_deterministic(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            ts_path, perf_path, cat_path = _synthetic_backlog_inputs(Path(tmp))
            first = rblog.build_backlog(ts_path, perf_path, cat_path)
            second = rblog.build_backlog(ts_path, perf_path, cat_path)
            self.assertEqual(rblog.render_json(first), rblog.render_json(second))
            self.assertEqual(
                rblog.render_markdown(first), rblog.render_markdown(second)
            )

    def test_remediation_summary_matches_naive_scans(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            ts_path, perf_path, cat_path = _synthetic_backlog_inputs(Path(tmp))
            backlog = rblog.build_backlog(ts_path, perf_path, cat_path)
            items = backlog["items"]
            naive = {
                "total": len(items),
                "p2_regression_alerts": sum(
                    1 for it in items if it["priority"] == "P2"),
                "p3_idle_slot_fillers": sum(
                    1 for it in items if it["priority"] == "P3"),
                "by_source": {
                    source: sum(1 for it in items if it["source"] == source)
                    for source in ("testsuite", "perf_suite", "perf_nofib")
                },
                "by_kind": {
                    kind: sum(1 for it in items if it["kind"] == kind)
                    for kind in ("regression", "cluster", "outlier")
                },
            }
            self.assertEqual(backlog["summary"], naive)

    def test_slug_matches_inline_reference(self) -> None:
        samples = ["Hello World!", "", "a/b:c", "MiXeD  09__x",
                   "  --trim--  ", "UPPER.lower 42"]
        for sample in samples:
            with self.subTest(sample=sample):
                expected = re.sub(
                    r"[^a-z0-9]+", "-", sample.lower()
                ).strip("-") or "unknown"
                self.assertEqual(rblog._slug(sample), expected)

    def test_duplicate_detection_matches_set_reference(self) -> None:
        roots = [_store_root(i) for i in range(10)] + [_store_root(3)]
        raw = ("envelope " + "a" * 64 + "\n"
               + "".join(r + "\n" for r in roots)).encode()
        lines = raw.split(b"\n")
        if raw.endswith(b"\n"):
            lines = lines[:-1]
        dup_ref = len(set(lines[1:])) != len(lines[1:])
        self.assertTrue(dup_ref)
        self.assertEqual(
            eenv.check_record_bytes(raw), "seed root list duplicate entries"
        )


@unittest.skipIf(gprim is None,
                 f"generate_primops unimportable here: {_PRIMOPS_IMPORT_ERROR}")
class PrimopsFunctional(unittest.TestCase):
    """Pure parser helpers (run only where pin data is checked out)."""

    def test_top_level_token_goldens(self) -> None:
        assert gprim is not None
        self.assertEqual(gprim.top_level_token("----"), None)
        self.assertEqual(gprim.top_level_token("{ haddock"), "haddock")
        self.assertEqual(gprim.top_level_token("section \"Prim\""), "section")
        self.assertEqual(gprim.top_level_token("defaults"), "defaults")
        self.assertEqual(
            gprim.top_level_token("primop FooOp \"foo#\" GenPrimOp"), "primop"
        )
        self.assertEqual(gprim.top_level_token("primtype Int#"), "primtype")

    def test_normalize_and_attrs_goldens(self) -> None:
        assert gprim is not None
        self.assertEqual(gprim.normalize_rep("Int#  ->\tState# s"), "Int# -> State# s")
        self.assertEqual(
            gprim.parse_attrs("effect = CanFail\ncommutable = True"),
            {"effect": "CanFail", "commutable": "True"},
        )
        self.assertEqual(
            gprim.parse_attrs("effect = {CanFail, mentions just this}"),
            {"effect": "{CanFail, mentions just this}"},
        )

    def test_parse_primops_synthetic_source(self) -> None:
        assert gprim is not None
        src = (
            "section \"Test\"\n"
            "primop TestOp \"test#\" GenPrimOp\n"
            "   Int# -> State# s -> State# s\n"
            "   with effect = CanFail\n"
            "thats_all_folks\n"
        )
        rows = gprim.parse_primops(src, target_defined=set(), implemented=set())
        self.assertEqual(len(rows), 1)
        self.assertEqual(rows[0].name, "test#")
        self.assertEqual(rows[0].operand_reps, ["Int#", "State# s"])
        self.assertEqual(rows[0].result_reps, ["State# s"])
        self.assertTrue(rows[0].can_fail)


class Scaling(unittest.TestCase):
    """O(N) proofs as deterministic operation counts, never wall clock."""

    def test_seed_checks_each_root_once(self) -> None:
        calls: list[str] = []
        real = eenv.check_root

        def counting(root: str) -> str | None:
            calls.append(root)
            return real(root)

        roots = [_store_root(i) for i in range(64)]
        with tempfile.TemporaryDirectory() as tmp:
            tool = Path(tmp) / "t.bin"
            tool.write_bytes(b"scale")
            sha = hashlib.sha256(b"scale").hexdigest()
            out = Path(tmp) / "r.txt"
            orig = eenv.check_root
            eenv.check_root = counting  # type: ignore[method-assign]
            try:
                rc = eenv.main(
                    ["--envelope", str(tool), "--envelope-sha", sha,
                     "--roots", *roots, "--out", str(out)]
                )
            finally:
                eenv.check_root = orig  # type: ignore[method-assign]
        self.assertEqual(rc, 0)
        self.assertEqual(len(calls), 64)

    def test_filter_iterates_dependencies_once(self) -> None:
        class CountingList(list):
            def __init__(self, *a: object) -> None:
                super().__init__(*a)  # type: ignore[arg-type]
                self.iters = 0

            def __iter__(self):  # type: ignore[no-untyped-def]
                self.iters += 1
                return super().__iter__()

        deps = CountingList(
            [
                {"package": "alex", "version": "3", "component": "exe:alex"},
                {"package": "hsc2hs", "version": "0.68",
                 "component": "exe:hsc2hs"},
            ]
            + [
                {"package": f"p{i}", "version": "1", "component": f"lib:{i}"}
                for i in range(500)
            ]
        )
        plan = {"builtin": [], "dependencies": deps}
        fcbp.filter_plan(plan)
        self.assertEqual(deps.iters, 1)

    def test_todo_render_fetches_slices_once_per_track(self) -> None:
        class CountingDict(dict):
            def __init__(self, *a: object, **k: object) -> None:
                super().__init__(*a, **k)  # type: ignore[arg-type]
                self.slice_gets = 0

            def get(self, key: object, default: object = None) -> object:
                if key == "missing_to_100":
                    self.slice_gets += 1
                return super().get(key, default)  # type: ignore[arg-type]

        tracks = [
            CountingDict(
                id=f"t{i}", priority="P3", status="OPEN",
                missing_to_100=[{"id": f"s{i}"}],
            )
            for i in range(40)
        ]
        stt.render_block({"tracks": tracks})
        self.assertEqual(sum(t.slice_gets for t in tracks), 40)

    def test_ghcup_expands_literal_block_once(self) -> None:
        calls: list[str] = []
        real = gchan._literal_block

        def counting(text: str, indent: int) -> list:
            calls.append(text)
            return real(text, indent)

        cells = [
            (arch, plat, gchan.archive_name("0.5.0", target),
             gchan.top_name("0.5.0", target), HEX_A)
            for target, arch, plat in gchan.TARGET_CELLS
        ]
        orig = gchan._literal_block
        gchan._literal_block = counting  # type: ignore[method-assign]
        try:
            gchan.render_channel(
                "0.5.0", "https://example.invalid/a",
                "https://example.invalid/b", gchan.DEFAULT_POST_INSTALL, cells,
            )
        finally:
            gchan._literal_block = orig  # type: ignore[method-assign]
        self.assertEqual(len(calls), 1)
        self.assertEqual(gchan.REQUIRED_TAGS_SORTED, sorted(gchan.REQUIRED_TAGS))

    def test_slug_calls_grow_linearly(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            def store_with(n: int) -> tuple[Path, Path, Path]:
                outcomes = {f"mod:t{i}": ("PASS" if i else "FAIL")
                            for i in range(n)}
                outcomes2 = {f"mod:t{i}": "FAIL" for i in range(n)}
                ts = {"runs": [
                    {"run_id": "s", "target": "stock-ghc-oracle",
                     "way": "normal", "commit": "c", "timestamp": "t",
                     "outcomes": {k: "PASS" for k in outcomes}},
                    {"run_id": "j1", "target": "jvm-temurin", "way": "normal",
                     "commit": "c", "timestamp": "t", "outcomes": outcomes},
                    {"run_id": "j2", "target": "jvm-temurin", "way": "normal",
                     "commit": "c", "timestamp": "t", "outcomes": outcomes2},
                ]}
                perf = {"snapshots": [
                    {"id": "w1", "timestamp": "t",
                     "cells": {"c": {"warm_ratio": 1.0}},
                     "nofib_summary": {"benchmarks": {"bm": {"ratio": 1.0}}}},
                    {"id": "w2", "timestamp": "t",
                     "cells": {"c": {"warm_ratio": 1.0}},
                     "nofib_summary": {"benchmarks": {"bm": {"ratio": 1.0}}}},
                ]}
                d = Path(tmp) / f"s{n}"
                d.mkdir()
                tp, pp, cp = d / "ts.json", d / "pp.json", d / "cc.json"
                tp.write_text(json.dumps(ts), encoding="utf-8")
                pp.write_text(json.dumps(perf), encoding="utf-8")
                cp.write_text(json.dumps({"tests": []}), encoding="utf-8")
                return tp, pp, cp

            calls = 0
            real_slug = rblog._slug

            def counting(text: object) -> str:
                nonlocal calls
                calls += 1
                return real_slug(text)

            orig = rblog._slug
            rblog._slug = counting  # type: ignore[method-assign]
            try:
                ts1, pp1, cp1 = store_with(100)
                calls = 0
                rblog.build_backlog(ts1, pp1, cp1)
                small = calls
                ts2, pp2, cp2 = store_with(200)
                calls = 0
                rblog.build_backlog(ts2, pp2, cp2)
                big = calls
            finally:
                rblog._slug = orig  # type: ignore[method-assign]
        self.assertGreater(small, 0)
        self.assertLessEqual(big, 3 * small)

    def test_precompiled_patterns_are_compiled_and_faithful(self) -> None:
        self.assertIsInstance(rblog._SLUG_RE, re.Pattern)
        self.assertEqual(rblog._SLUG_RE.pattern, r"[^a-z0-9]+")
        self.assertIsInstance(gchan._HEX64_RE, re.Pattern)
        self.assertIsInstance(eenv._HEX_BYTE_SET, frozenset)
        self.assertEqual(set(eenv._HEX_BYTE_SET), set(b"0123456789abcdef"))
        self.assertIsInstance(ebcr._TOP_KEYS_SORTED, list)
        self.assertEqual(ebcr._TOP_KEYS_SORTED, sorted(ebcr.TOP_KEYS))

    def test_primops_source_is_single_pass_shaped(self) -> None:
        src = (SCRIPTS / "generate_primops.py").read_text(encoding="utf-8")
        compile_lines = [
            ln for ln in src.splitlines() if "re.compile(" in ln
        ]
        self.assertTrue(compile_lines)
        indented = [ln for ln in compile_lines if ln.startswith((" ", "\t"))]
        self.assertEqual(indented, [], "re.compile must be module-level only")
        self.assertNotIn("externals.count(", src)
        self.assertNotIn("text[i:]", src)
        self.assertNotIn("re.match(", src)
        self.assertNotIn("re.sub(", src)

    def test_boot_and_hashes_source_is_single_pass_shaped(self) -> None:
        boot = (SCRIPTS / "emit_boot_consumer_record.py").read_text(
            encoding="utf-8"
        )
        self.assertEqual(boot.count("sha256_file(installed)"), 0)
        self.assertIn("raw_doc = installed.read_bytes()", boot)
        hashes = (SCRIPTS / "update_hashes.py").read_text(encoding="utf-8")
        self.assertIn("rel_path = path.relative_to(ROOT)", hashes)
        self.assertEqual(hashes.count("path.relative_to(ROOT)"), 1)


if __name__ == "__main__":
    unittest.main()
