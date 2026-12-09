#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Stackage 9.14 L1 conformance offload driver (w255-16).

Extends Stackage conformance beyond L0 (``71`` packages) to L1 (``App
Closure``, ``STACKAGE_LAYERS["L1"]["target_count"] == 300``) by
orchestrating ``scripts/run_stackage_matrix.py --layer L1`` across
``x86_64-linux-9`` via ``scripts/remote_ssh.sh`` (sharded execution +
provenance-gated receipt merge).

The driver itself never compiles a package: it plans deterministic
round-robin shards, prints (``--dry-run``) or runs (``--execute``) the
exact ``remote_ssh.sh`` per-shard commands, and merges the resulting
shard receipts only after every receipt passes the provenance gate
(``check_receipt_provenance``): canonical matrix ``tool``/``schema``/
``tool_version`` (stale receipts refused), canonical remote host/arch
(foreign receipts refused), canonical variant keys from
``scripts/compiler_variants.py`` (``VARIANT_ORDER``), canonical layer
tags, and recomputed digest fidelity (probe-kernel oracle bytes and
per-cell suite-stdout hashes).

Usage::

    python3 scripts/run_stackage_l1_driver.py --check \\
        --packages-file /tmp/l1.json
    python3 scripts/run_stackage_l1_driver.py --dry-run --shards 4 \\
        --packages-file /tmp/l1.json
    python3 scripts/run_stackage_l1_driver.py --execute --shards 4 \\
        --packages-file /tmp/l1.json --receipt-dir /tmp/l1-shards \\
        --out /tmp/stackage-matrix-l1.json
    python3 scripts/run_stackage_l1_driver.py --merge-receipts \\
        '/tmp/l1-shards/*.json' --out /tmp/stackage-matrix-l1.json

Note [Hermetic L1 package list]: the L1 snapshot manifest
(``docs/reports/stackage-l1-packages.json``) does not exist yet, so the
CLI accepts ``--packages-file`` (JSON list of ``{name, version}``) for
offline planning. Without it the driver falls back to the smoke set's
``L1`` slice (currently empty: the pinned smoke set is L0-only), which
``--check`` reports honestly instead of fabricating L1 coverage.
"""

from __future__ import annotations

import argparse
import glob
import hashlib
import json
import subprocess
import sys
from pathlib import Path

try:
    from scripts.compiler_variants import VARIANT_ORDER  # noqa: F401
except ImportError:  # direct ``scripts/`` execution puts helpers on sys.path
    from compiler_variants import VARIANT_ORDER  # noqa: F401

try:
    from scripts import run_stackage_matrix as matrix
except ImportError:
    import run_stackage_matrix as matrix  # type: ignore[no-redef]

REPO = Path(__file__).resolve().parents[1]
REMOTE_SSH = REPO / "scripts" / "remote_ssh.sh"

#: Layer orchestrated by this driver (single concern: L1 only).
LAYER = "L1"
#: Canonical Linux campaign host (short alias ``linux-9`` normalizes here).
REMOTE_HOST = "x86_64-linux-9"
#: Expected ``<arch>-<os>`` tag of receipts executed on ``REMOTE_HOST``.
REMOTE_ARCH = "x86_64-linux"
#: L1 snapshot manifest (future); absent until the L1 snapshot lands.
L1_MANIFEST_REL = Path("docs/reports/stackage-l1-packages.json")

DRIVER_TOOL = "run_stackage_l1_driver.py"
DRIVER_VERSION = "1.0"


def canonical_variants() -> list[str]:
    """Canonical variant keys in ``VARIANT_ORDER`` order (single source)."""
    return list(matrix.VARIANT_ORDER)


def check_variant_keys(variants: list[str]) -> list[str]:
    """Fail-closed variant-key gate; ``[]`` means every key is canonical."""
    problems: list[str] = []
    seen: set[str] = set()
    for raw in variants:
        key = str(raw)
        if key not in matrix._VARIANT_ORDER_SET:
            problems.append(
                "unknown variant %r, want one of %s"
                % (raw, ", ".join(matrix.VARIANT_ORDER))
            )
        elif key in seen:
            problems.append("duplicate variant %r" % (raw,))
        else:
            seen.add(key)
    return problems


def parse_shard_count(raw: object) -> int:
    """Validate ``--shards``; fail closed on anything but an int >= 1."""
    try:
        count = int(str(raw))
    except (TypeError, ValueError):
        raise ValueError("bad --shards %r, need an integer >= 1" % (raw,))
    if count < 1:
        raise ValueError("bad --shards %r, need an integer >= 1" % (raw,))
    return count


def plan_shards(packages: list[str], nshards: int) -> list[list[str]]:
    """Deterministic round-robin shard plan over *packages* (input order).

    Shard ``k`` (1-based) owns indices ``i`` with ``i % nshards == k-1``,
    mirroring :func:`run_stackage_matrix.select_packages` sharding so a
    shard receipt keyed ``K/N`` always covers the same packages.
    """
    count = parse_shard_count(nshards)
    plan: list[list[str]] = [[] for _ in range(count)]
    for i, name in enumerate(packages):
        plan[i % count].append(str(name))
    return plan


def local_matrix_argv(
    *,
    shard_k: int,
    nshards: int,
    variants: list[str],
    out: str,
    jobs: int,
    timeout: float,
) -> list[str]:
    """Local ``run_stackage_matrix.py --layer L1`` argv for shard ``K/N``."""
    cmd = [
        "python3",
        "scripts/run_stackage_matrix.py",
        "--layer",
        LAYER,
        "--all",
        "--shard",
        "%d/%d" % (shard_k, nshards),
        "--out",
        out,
        "--jobs",
        str(jobs),
        "--timeout",
        str(timeout),
    ]
    for key in variants:
        cmd.extend(["--variant", key])
    return cmd


def remote_shard_argv(host: str, matrix_argv: list[str]) -> list[str]:
    """Route one shard's matrix argv through ``scripts/remote_ssh.sh``.

    Fail closed on unknown hosts via
    :func:`run_stackage_matrix.normalize_remote_host` (a typo never
    silently targets the wrong machine).
    """
    return matrix.remote_ssh_argv(host, *matrix_argv)


def shard_remote_receipt(host: str, shard_k: int, nshards: int) -> str:
    """Remote ``--out`` path for shard ``K/N`` on *host*."""
    work = matrix.default_remote_work(host)
    assert work is not None  # fail closed: a host always has scratch here
    return "%s/l1-shard-%dof%d.json" % (work, shard_k, nshards)


def rsync_receipt_argv(host: str, remote_path: str, local_path: str) -> list[str]:
    """``remote_ssh.sh --rsync`` argv fetching one shard receipt home."""
    resolved = matrix.normalize_remote_host(host)
    assert resolved is not None
    return [
        str(REMOTE_SSH),
        "--rsync",
        "%s:%s" % (resolved, remote_path),
        local_path,
    ]


def _fresh_suite_stdout_blob(cell: dict) -> str | None:
    """Joined stdout of fresh (non-legacy executed) suites, else ``None``."""
    suites = cell.get("suites")
    if not isinstance(suites, list):
        return None
    parts = [
        str(s.get("stdout", ""))
        for s in suites
        if isinstance(s, dict)
        and not s.get("legacy", False)
        and str(s.get("status", "")).upper() in ("PASS", "FAIL")
    ]
    if not parts:
        return None
    return "".join(parts)


def verify_probe_digests(packages: list[dict]) -> list[str]:
    """Probe-kernel oracle fidelity over ``{name, version}`` records.

    Recomputes :func:`run_stackage_matrix.probe_kernel_source` and checks
    the seeded checksum round-trips (``INV-TEST-004``: the exact bytes
    whose stdout hash the differential comparison consumes).
    """
    problems: list[str] = []
    for pkg in packages:
        if not isinstance(pkg, dict):
            problems.append("package record is not an object: %r" % (pkg,))
            continue
        name, version = pkg.get("name"), pkg.get("version")
        if not isinstance(name, str) or not name.strip():
            problems.append("package record has no name: %r" % (pkg,))
            continue
        if not isinstance(version, str) or not version.strip():
            problems.append("package %r has no version" % (name,))
            continue
        src, expected = matrix.probe_kernel_source(name, version)
        seed = int(
            hashlib.sha256(f"{name}-{version}".encode()).hexdigest()[:8], 16
        )
        want = f"probe:{(seed * 1103515245 + 12345) % 2147483648}\n"
        if expected != want or str(seed) not in src:
            problems.append(
                "probe-kernel digest fidelity drift for %s-%s"
                % (name, version)
            )
    return problems


def verify_cell_digest_fidelity(cells: dict) -> list[str]:
    """Per-cell suite-stdout hash fidelity; skips unexecuted cells."""
    problems: list[str] = []
    for key in sorted(cells):
        cell = cells[key]
        if not isinstance(cell, dict):
            problems.append("cell %r is not an object" % (key,))
            continue
        if cell.get("status") not in ("PASS", "FAIL"):
            continue  # unexecuted cells carry no digest obligation
        blob = _fresh_suite_stdout_blob(cell)
        if blob is None:
            continue  # no fresh suites: lane92 stamps, nothing to verify
        want = hashlib.sha256(blob.encode()).hexdigest()
        got = cell.get("test_suite_stdout_sha256")
        if not isinstance(got, str) or got != want:
            problems.append(
                "suite-stdout digest mismatch for cell %r "
                "(package %r variant %r)"
                % (key, cell.get("package"), cell.get("variant"))
            )
    return problems


def check_receipt_provenance(
    doc: object, *, expected_host: str = REMOTE_HOST
) -> list[str]:
    """Fail-closed provenance gate for one shard receipt doc.

    Foreign (wrong host/arch, unknown variants, non-canonical layers) and
    stale (wrong ``tool``/``schema``/``tool_version``) receipts are
    reported as problem strings; ``[]`` means the receipt is admissible.
    Never raises on malformed input (the merge caller turns problems into
    a refusal instead of a crash).
    """
    problems: list[str] = []
    if not isinstance(doc, dict):
        return ["receipt is not a JSON object"]
    if doc.get("tool") != matrix.TOOL:
        problems.append(
            "foreign receipt tool %r, want %r"
            % (doc.get("tool"), matrix.TOOL)
        )
    if doc.get("schema") != matrix.SCHEMA:
        problems.append(
            "stale receipt schema %r, want %r"
            % (doc.get("schema"), matrix.SCHEMA)
        )
    if doc.get("tool_version") != matrix.TOOL_VERSION:
        problems.append(
            "stale receipt tool_version %r, want %r"
            % (doc.get("tool_version"), matrix.TOOL_VERSION)
        )
    try:
        got_host = matrix.normalize_remote_host(doc.get("remote_host"))  # type: ignore[arg-type]
    except (ValueError, AssertionError, AttributeError, TypeError):
        got_host = "INVALID"
    want_host = matrix.normalize_remote_host(expected_host)
    if got_host != want_host:
        problems.append(
            "foreign receipt host %r, want %r"
            % (doc.get("remote_host"), expected_host)
        )
    if doc.get("remote_arch") != matrix.host_os_arch(expected_host):
        problems.append(
            "foreign receipt arch %r, want %r"
            % (doc.get("remote_arch"), matrix.host_os_arch(expected_host))
        )
    variants = doc.get("variants")
    if not isinstance(variants, list) or not variants:
        problems.append("receipt has no variant list")
    else:
        for key in variants:
            if str(key) not in matrix._VARIANT_ORDER_SET:
                problems.append("foreign receipt variant %r" % (key,))
    cells = doc.get("cells")
    if not isinstance(cells, dict) or not cells:
        problems.append("receipt has no cells mapping")
    else:
        for key in sorted(cells):
            cell = cells[key]
            if not isinstance(cell, dict):
                problems.append("cell %r is not an object" % (key,))
                continue
            if str(cell.get("variant")) not in matrix._VARIANT_ORDER_SET:
                problems.append(
                    "foreign cell variant %r in cell %r"
                    % (cell.get("variant"), key)
                )
            if str(cell.get("layer")) not in matrix.STACKAGE_LAYERS:
                problems.append(
                    "non-canonical cell layer %r in cell %r"
                    % (cell.get("layer"), key)
                )
    return problems


def merge_receipts(
    docs: list[dict], *, expected_host: str = REMOTE_HOST
) -> tuple[dict, dict]:
    """Provenance-gated additive merge of shard receipt docs.

    Every doc must pass :func:`check_receipt_provenance` first; any
    foreign/stale receipt raises ``ValueError`` and nothing merges (fail
    closed: the caller must refuse to write, never clobber good state
    with misattributed cells). Digest fidelity is verified over the
    merged cells before returning.
    """
    if not docs:
        raise ValueError("no shard receipts to merge")
    refused: list[str] = []
    for i, doc in enumerate(docs):
        for problem in check_receipt_provenance(
            doc, expected_host=expected_host
        ):
            refused.append("receipt #%d: %s" % (i, problem))
        # Pre-merge digest gate: the matrix merge recomputes suite-stdout
        # hashes from suite blobs (self-healing), so tampering is only
        # visible before the merge. A tampered receipt is refused here.
        cells_obj = doc.get("cells") if isinstance(doc, dict) else None
        if isinstance(cells_obj, dict):
            for problem in verify_cell_digest_fidelity(cells_obj):
                refused.append("receipt #%d: %s" % (i, problem))
    if refused:
        raise ValueError(
            "refusing to merge %d foreign/stale receipt(s): %s"
            % (len(refused), "; ".join(refused))
        )
    cells, summary = matrix.merge_shards(docs)
    digest_problems = verify_cell_digest_fidelity(cells)
    if digest_problems:
        raise ValueError(
            "refusing to merge: digest fidelity failed: %s"
            % ("; ".join(digest_problems),)
        )
    return cells, summary


def load_l1_packages(
    repo: Path, packages_file: str | None
) -> list[dict]:
    """Load L1 ``{name, version}`` records for planning/checks.

    ``--packages-file`` (JSON list, or ``{"packages": [...]}``) wins for
    hermetic offline planning; otherwise the L1 snapshot manifest, then
    the smoke set's ``L1`` slice (currently empty: the pinned smoke set
    is L0-only). Fail closed (``SystemExit``) on malformed input.
    """
    if packages_file is not None:
        try:
            raw = json.loads(Path(packages_file).read_text(encoding="utf-8"))
        except (OSError, ValueError) as exc:
            raise SystemExit(
                "error: cannot load --packages-file %s: %s"
                % (packages_file, exc)
            )
        items = raw.get("packages") if isinstance(raw, dict) else raw
        if not isinstance(items, list) or not items:
            raise SystemExit(
                "error: --packages-file %s has no package list"
                % (packages_file,)
            )
        out: list[dict] = []
        for entry in items:
            if not isinstance(entry, dict) or not isinstance(
                entry.get("name"), str
            ):
                raise SystemExit(
                    "error: malformed package entry %r" % (entry,)
                )
            out.append(
                {
                    "name": entry["name"],
                    "version": str(entry.get("version", "unknown")),
                    "layer": LAYER,
                }
            )
        out.sort(key=lambda p: str(p["name"]))
        return out
    manifest = repo / L1_MANIFEST_REL
    if manifest.is_file():
        try:
            raw = json.loads(manifest.read_text(encoding="utf-8"))
        except (OSError, ValueError) as exc:
            raise SystemExit(
                "error: cannot load %s: %s" % (L1_MANIFEST_REL, exc)
            )
        items = raw.get("packages") if isinstance(raw, dict) else raw
        if isinstance(items, list) and items:
            return [
                {
                    "name": str(p.get("name")),
                    "version": str(p.get("version", "unknown")),
                    "layer": LAYER,
                }
                for p in items
                if isinstance(p, dict) and isinstance(p.get("name"), str)
            ]
    try:
        smoke = matrix.load_smoke_set(repo)
    except SystemExit as exc:
        raise SystemExit(
            "error: no L1 manifest and %s" % (exc,)
        )
    return [
        {"name": p["name"], "version": p["version"], "layer": LAYER}
        for p in smoke
        if matrix.layer_of(p) == LAYER
    ]


def _default_runner(argv: list[str], timeout: float) -> int:
    """Bounded default process runner (return code only)."""
    try:
        proc = subprocess.run(
            argv,
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            timeout=timeout,
        )
    except subprocess.TimeoutExpired:
        print("timeout: %s" % (" ".join(argv),), file=sys.stderr)
        return 124
    return proc.returncode


def build_parser() -> argparse.ArgumentParser:
    ap = argparse.ArgumentParser(
        description="Stackage L1 offload driver "
        "(matrix --layer L1 across x86_64-linux-9, sharded + gated merge)"
    )
    ap.add_argument("--remote-host", default=REMOTE_HOST)
    ap.add_argument("--shards", default=4, type=int)
    ap.add_argument("--variant", action="append", default=[])
    ap.add_argument("--jobs", default=4, type=int)
    ap.add_argument("--timeout", default=1500.0, type=float)
    ap.add_argument("--receipt-dir", default="docs/reports/stackage-l1-shards")
    ap.add_argument("--out", default="docs/reports/stackage-matrix-l1.json")
    ap.add_argument("--packages-file", default=None)
    mode = ap.add_mutually_exclusive_group(required=True)
    mode.add_argument("--dry-run", action="store_true")
    mode.add_argument("--check", action="store_true")
    mode.add_argument("--merge-receipts", nargs="+", default=None)
    mode.add_argument("--execute", action="store_true")
    return ap


def main(argv: list[str] | None = None, runner=None) -> int:
    ap = build_parser()
    args = ap.parse_args(argv)
    run = runner if runner is not None else _default_runner

    try:
        remote_host = matrix.normalize_remote_host(args.remote_host)
    except ValueError as exc:
        print("error: %s" % (exc,), file=sys.stderr)
        return 2
    if remote_host is None:
        print("error: --remote-host is required (want %s)" % (REMOTE_HOST,),
              file=sys.stderr)
        return 2
    try:
        nshards = parse_shard_count(args.shards)
    except ValueError as exc:
        print("error: %s" % (exc,), file=sys.stderr)
        return 2
    try:
        variants = matrix.parse_variants(args.variant or None)
    except SystemExit as exc:
        print(str(exc), file=sys.stderr)
        return 2
    key_problems = check_variant_keys(variants)
    if key_problems:
        print("stackage-l1 --check FAILED:", file=sys.stderr)
        for problem in key_problems:
            print("  - %s" % (problem,), file=sys.stderr)
        return 2
    if args.jobs < 1:
        print("error: --jobs must be >= 1", file=sys.stderr)
        return 2
    if args.timeout <= 0 or args.timeout > 1800:
        print("error: --timeout must be in (0, 1800]", file=sys.stderr)
        return 2

    if args.merge_receipts is not None:
        paths: list[str] = []
        for pattern in args.merge_receipts:
            expanded = glob.glob(pattern)
            paths.extend(expanded if expanded else [pattern])
        docs = []
        for path in sorted(set(paths)):
            try:
                docs.append(
                    json.loads(Path(path).read_text(encoding="utf-8"))
                )
            except (OSError, ValueError) as exc:
                print("error: cannot load receipt %s: %s" % (path, exc),
                      file=sys.stderr)
                return 2
        try:
            cells, summary = merge_receipts(
                docs, expected_host=remote_host
            )
        except ValueError as exc:
            print("error: %s" % (exc,), file=sys.stderr)
            return 2
        out = Path(args.out)
        out.parent.mkdir(parents=True, exist_ok=True)
        merged_doc = {
            "schema": matrix.SCHEMA,
            "tool": matrix.TOOL,
            "tool_version": matrix.TOOL_VERSION,
            "driver": DRIVER_TOOL,
            "driver_version": DRIVER_VERSION,
            "shard": "merged-l1",
            "layer": LAYER,
            "packages": sorted({k.split("\0")[0] for k in cells}),
            "variants": variants,
            "cells": cells,
            "summary": summary,
            "remote_host": remote_host,
            "remote_arch": matrix.host_os_arch(remote_host),
        }
        out.write_text(
            json.dumps(merged_doc, indent=2, sort_keys=True) + "\n",
            encoding="utf-8",
        )
        print("merged %d L1 receipt(s): %d cells -> %s"
              % (len(docs), summary["cells_total"], out))
        return 0

    packages = load_l1_packages(REPO, args.packages_file)
    names = [str(p["name"]) for p in packages]
    plan = plan_shards(names, nshards)

    if args.check:
        problems = verify_probe_digests(packages)
        print("check: %d L1 packages x %d variants = %d cells "
              "(%d shards, remote=%s (%s))"
              % (len(packages), len(variants),
                 len(packages) * len(variants), nshards,
                 remote_host, matrix.host_os_arch(remote_host)))
        print("check: probe-kernel digest fidelity over %d kernels: %s"
              % (len(packages), "OK" if not problems else "FAILED"))
        print("check: variant keys: %s"
              % (", ".join(variants) if variants else "none"))
        if not packages:
            print("check: note: L1 package list is empty here (smoke set "
                  "is L0-only and no --packages-file was given); pass "
                  "--packages-file for the L1 snapshot once it lands")
        if problems:
            print("stackage-l1 --check FAILED:")
            for problem in problems:
                print("  - %s" % (problem,))
            return 2
        print("stackage-l1 --check OK "
              "(%d L1 packages, %d variants)" % (len(packages), len(variants)))
        return 0

    shard_cmds: list[tuple[int, list[str], str, str]] = []
    for k in range(1, nshards + 1):
        remote_out = shard_remote_receipt(remote_host, k, nshards)
        local_argv = local_matrix_argv(
            shard_k=k, nshards=nshards, variants=variants,
            out=remote_out, jobs=args.jobs, timeout=args.timeout,
        )
        shard_cmds.append(
            (k, remote_shard_argv(remote_host, local_argv), remote_out,
             str(Path(args.receipt_dir) / ("l1-shard-%dof%d.json" % (k, nshards))))
        )

    if args.dry_run:
        for k, cmd, remote_out, local_path in shard_cmds:
            print("shard %d/%d: %d packages -> %s"
                  % (k, nshards, len(plan[k - 1]), remote_out))
            print("  " + " ".join(cmd))
            print("  rsync: " + " ".join(
                rsync_receipt_argv(remote_host, remote_out, local_path)))
        print("dry-run: %d L1 packages x %d variants = %d cells "
              "(%d shards, remote=%s (%s))"
              % (len(names), len(variants), len(names) * len(variants),
                 nshards, remote_host, matrix.host_os_arch(remote_host)))
        return 0

    # --execute: run each shard on the remote host, rsync receipts home,
    # then provenance-gated merge into --out.
    failures: list[str] = []
    for k, cmd, remote_out, local_path in shard_cmds:
        rc = run(cmd, args.timeout)
        if rc != 0:
            failures.append("shard %d/%d remote run failed (rc=%s)"
                            % (k, nshards, rc))
            continue
        rc = run(rsync_receipt_argv(remote_host, remote_out, local_path),
                 args.timeout)
        if rc != 0:
            failures.append("shard %d/%d rsync failed (rc=%s)"
                            % (k, nshards, rc))
    if failures:
        for failure in failures:
            print("error: %s" % (failure,), file=sys.stderr)
        return 2
    docs = []
    for _, _, _, local_path in shard_cmds:
        try:
            docs.append(json.loads(Path(local_path).read_text(encoding="utf-8")))
        except (OSError, ValueError) as exc:
            print("error: cannot load receipt %s: %s" % (local_path, exc),
                  file=sys.stderr)
            return 2
    try:
        cells, summary = merge_receipts(docs, expected_host=remote_host)
    except ValueError as exc:
        print("error: %s" % (exc,), file=sys.stderr)
        return 2
    out = Path(args.out)
    out.parent.mkdir(parents=True, exist_ok=True)
    out.write_text(
        json.dumps({
            "schema": matrix.SCHEMA,
            "tool": matrix.TOOL,
            "tool_version": matrix.TOOL_VERSION,
            "driver": DRIVER_TOOL,
            "driver_version": DRIVER_VERSION,
            "shard": "merged-l1",
            "layer": LAYER,
            "packages": sorted({k.split("\0")[0] for k in cells}),
            "variants": variants,
            "cells": cells,
            "summary": summary,
            "remote_host": remote_host,
            "remote_arch": matrix.host_os_arch(remote_host),
        }, indent=2, sort_keys=True) + "\n",
        encoding="utf-8",
    )
    print("executed %d L1 shard(s): %d cells -> %s"
          % (len(docs), summary["cells_total"], out))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
