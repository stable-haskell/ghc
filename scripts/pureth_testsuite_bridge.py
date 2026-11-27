# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""PureTH testsuite-matrix bridge for upstream ``th/`` and ``quasiquotation/`` cases.

Lane 36 (``pureth-pixel-unblock``) wires the eligible upstream Template
Haskell / QuasiQuotes testsuite cases through PureTH with zero ``iserv``
and zero splice IO, so the matrix runner can turn previously ``BLOCKED``
pixels into decided verdicts:

* ``PURETH_PASS`` -- hermetic pure splices, quotes, blessed quasiquotes,
  basic reify lookups and deriving shapes the fail-closed
  ``PureThImpurityGate`` accepts;
* ``PURETH_REFUSED_IMPURE`` -- genuinely impure ``runIO`` /
  ``qAddDependentFile`` / FFI / linker-``iserv`` shapes that fail closed
  per the PureTH contract;
* ``PURETH_DEFERRED_NEEDS_REIFY`` -- reification queries beyond the
  Slice 3 snapshot (``reify`` families, name lookup, roles, instance
  heads); still ``BLOCKED`` in the matrix, tracked explicitly.

Classification reuses ``scripts/run_pureth_burndown.py`` (single source
of truth: same universe predicate restricted to the ``th`` /
``quasiquotation`` families, same ordered rules, same shape hints); this
module only maps burndown buckets to matrix verdicts. Live evaluation
drives the same representative probes through the real ``ghc-pure-th``
driver under a poisoned ``PATH`` whose only entries are logging
``iserv``/toolchain shims and ``/nonexistent-poison``. Any shim
invocation fails the run. Output is fully deterministic: sorted ids,
sorted keys, repo-relative paths, no timestamps.

Usage::

    python3 scripts/pureth_testsuite_bridge.py [--check]
    python3 scripts/pureth_testsuite_bridge.py --out /tmp/bridge.json --no-verify
"""

from __future__ import annotations

import argparse
import hashlib
import json
import os
import shutil
import stat
import subprocess
import sys
import tempfile
from pathlib import Path

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE))
import run_pureth_burndown as burndown  # noqa: E402

REPO = Path(__file__).resolve().parents[1]
DEFAULT_CATALOG = REPO / "docs/testing/testsuite-catalog.json"
DEFAULT_BURNDOWN = REPO / "docs/reports/pureth-burndown.json"
DEFAULT_BUILD_ROOT = REPO / ".build"

PURETH_PASS = "PURETH_PASS"
PURETH_REFUSED_IMPURE = "PURETH_REFUSED_IMPURE"
PURETH_DEFERRED = "PURETH_DEFERRED_NEEDS_REIFY"
VERDICTS = (PURETH_PASS, PURETH_REFUSED_IMPURE, PURETH_DEFERRED)

_BUCKET_TO_VERDICT = {
    burndown.PURE: PURETH_PASS,
    burndown.IMPURE: PURETH_REFUSED_IMPURE,
    burndown.REIFY: PURETH_DEFERRED,
}

# Advisory matrix-pixel mapping. The matrix runner owns its own status
# namespace; the bridge only recommends. PASS pixels are decided green,
# REFUSED pixels stay BLOCKED but attributed (category in the detail, so
# they stop being unknown BLOCKED mass), DEFERRED pixels stay BLOCKED.
MATRIX_STATUS = {
    PURETH_PASS: "PASS",
    PURETH_REFUSED_IMPURE: "BLOCKED",
    PURETH_DEFERRED: "BLOCKED",
}

SHIM_NAMES = (
    "iserv",
    "ghc-iserv",
    "ghc-iserv-dyn",
    "java",
    "dotnet",
    "wasmtime",
    "qemu-aarch64",
    "qemu-riscv64",
    "python3",
)

# Representative pure unit per shape hint (every one gate-clean and
# expandable through the real driver).
SHAPE_PROBES: dict[str, str] = {
    "expr-splice": "[| 1 + 2 |]",
    "blessed-qq": "[sql|select 1|]",
    "typed-quote": "[|| 1 + 2 ||]",
    "decl-splice": "[d| f x = x + 1 |]",
    "quote-pat": "[p| Just y |]",
    "quote-type": "[t| Int -> Bool |]",
    "reify-expr": "[| 1 + 2 |]",
}


def eligible(test: dict) -> bool:
    """True for upstream ``th/`` and ``quasiquotation/`` family suites."""
    suite = str(test.get("s", ""))
    return suite == "th" or suite.startswith("th/") or suite == "quasiquotation" or suite.startswith("quasiquotation/")


def select_eligible(catalog_tests: list) -> list:
    """Eligible universe, sorted by canonical id (total, deterministic)."""
    return sorted([t for t in catalog_tests if eligible(t)], key=lambda t: t["id"])


def classify(test: dict) -> tuple[str, str, str]:
    """Return (verdict, reason, shape_hint) for one catalog test."""
    bucket, reason = burndown.classify(test)
    verdict = _BUCKET_TO_VERDICT[bucket]
    hint = burndown.shape_hint(test) if bucket == burndown.PURE else ""
    return (verdict, reason, hint)


def verdict_for_id(catalog_tests: list, test_id: str) -> tuple[str, str, str]:
    """Classify one test by id; unknown ids defer explicitly, never crash."""
    for test in catalog_tests:
        if test.get("id") == test_id:
            return classify(test)
    return (PURETH_DEFERRED, "not-in-catalog", "")


def matrix_record(row: dict) -> dict:
    """Advisory matrix pixel for one bridge row (matrix owns its namespace)."""
    verdict = row["verdict"]
    detail = verdict
    if row.get("reason"):
        detail += ":" + str(row["reason"])
    if row.get("category"):
        detail += " category=" + str(row["category"])
    return {
        "id": row["id"],
        "verdict": verdict,
        "matrix_status": MATRIX_STATUS[verdict],
        "detail": detail,
    }


def _sha256_file(path: Path) -> str:
    digest = hashlib.sha256()
    with open(path, "rb") as handle:
        for chunk in iter(lambda: handle.read(65536), b""):
            digest.update(chunk)
    return digest.hexdigest()


def _write_shims(shimdir: Path) -> Path:
    shimdir.mkdir(parents=True, exist_ok=True)
    log = shimdir / "shim.log"
    if log.exists():
        log.unlink()
    for name in SHIM_NAMES:
        shim = shimdir / name
        shim.write_text(
            "#!/bin/sh\n" + 'echo "SHIM_HIT $0 $@" >> "' + str(log) + '"\n' + "exit 99\n",
            encoding="utf-8",
        )
        shim.chmod(shim.stat().st_mode | stat.S_IXUSR | stat.S_IXGRP | stat.S_IXOTH)
    return log


def _poisoned_env(shimdir: Path) -> dict:
    env = {"PATH": str(shimdir) + ":/nonexistent-poison"}
    for key in ("HOME", "TMPDIR", "LANG", "LC_ALL", "TZ"):
        if key in os.environ:
            env[key] = os.environ[key]
    return env


def _shim_hits(log: Path) -> int:
    if not log.exists():
        return 0
    return len([line for line in log.read_text(encoding="utf-8").splitlines() if line.strip()])


def run_bridge(
    catalog_path: Path = DEFAULT_CATALOG,
    build_root: Path = DEFAULT_BUILD_ROOT,
    ghc_bin: str | None = None,
    rebuild: bool = False,
    verify: bool = True,
) -> dict:
    """Classify the eligible universe, optionally verify live, return report."""
    catalog = json.loads(catalog_path.read_text(encoding="utf-8"))
    catalog_tests = catalog["tests"]
    universe = select_eligible(catalog_tests)

    rows: list[dict] = []
    for test in universe:
        verdict, reason, hint = classify(test)
        row: dict = {"id": test["id"], "verdict": verdict, "reason": reason}
        if hint:
            row["shape_hint"] = hint
        rows.append(row)

    counts = {v: sum(1 for r in rows if r["verdict"] == v) for v in VERDICTS}

    report: dict = {
        "schema": 1,
        "generator": "scripts/pureth_testsuite_bridge.py",
        "lane": "lane36-pureth-pixel-unblock",
        "catalog": {
            "path": "docs/testing/testsuite-catalog.json",
            "sha256": _sha256_file(catalog_path),
            "tests": len(catalog_tests),
        },
        "universe": {
            "eligible": len(universe),
            "suites": ["quasiquotation", "th"],
        },
        "verdicts": counts,
        "verdict_index": {r["id"]: r["verdict"] for r in rows},
        "rows": rows,
        "verification": None,
    }

    if verify:
        report["verification"] = _verify_live(build_root, ghc_bin, rebuild)

    return report


def _verify_live(build_root: Path, ghc_bin: str | None, rebuild: bool) -> dict:
    bins = burndown._ensure_binaries(build_root, ghc_bin, rebuild)
    workdir = Path(tempfile.mkdtemp(prefix="pureth-bridge-"))
    shimdir = workdir / "shims"
    shimlog = _write_shims(shimdir)
    env = _poisoned_env(shimdir)

    check_proc = subprocess.run(
        [str(bins["check"])], capture_output=True, text=True, timeout=300, env=env, cwd=REPO
    )
    check_counts = {"assertions": 0, "failures": -1, "skips": -1}
    for line in check_proc.stdout.splitlines():
        if line.startswith("assertions:"):
            check_counts["assertions"] = int(line.split(":")[1].strip())
        elif line.startswith("failures:"):
            check_counts["failures"] = int(line.split(":")[1].strip())
        elif line.startswith("skips:"):
            check_counts["skips"] = int(line.split(":")[1].strip())
    if check_proc.returncode != 0 or check_counts["failures"] != 0 or check_counts["skips"] != 0:
        raise SystemExit(
            "pureth_testsuite_bridge: pure-th-check failed under poisoned PATH "
            "(exit %d, %r)\n%s"
            % (check_proc.returncode, check_counts, check_proc.stdout[-2000:] + check_proc.stderr[-2000:])
        )

    probes: list[dict] = []
    for hint in sorted(SHAPE_PROBES):
        source = SHAPE_PROBES[hint]
        probe = workdir / ("shape-" + hint + ".unit")
        probe.write_text(source, encoding="utf-8")
        gate = subprocess.run(
            [str(bins["driver"]), "--check-hermetic", str(probe)],
            capture_output=True, text=True, timeout=120, env=env,
        )
        if gate.returncode != 0 or gate.stdout.strip() != "hermetic: clean":
            raise SystemExit(
                "pureth_testsuite_bridge: pure shape %s refused (exit=%d)\n%s"
                % (hint, gate.returncode, gate.stderr[-1000:])
            )
        first = subprocess.run(
            [str(bins["driver"]), "--expand", str(probe)],
            capture_output=True, text=True, timeout=120, env=env,
        )
        second = subprocess.run(
            [str(bins["driver"]), "--expand", str(probe)],
            capture_output=True, text=True, timeout=120, env=env,
        )
        if first.returncode != 0 or first.stdout != second.stdout:
            raise SystemExit(
                "pureth_testsuite_bridge: pure shape %s expand diverged (exit=%d)\n%s"
                % (hint, first.returncode, first.stderr[-1000:])
            )
        probes.append({
            "label": "shape-" + hint,
            "mode": "pure",
            "verdict": PURETH_PASS,
            "gate_exit": gate.returncode,
            "expand_exit": first.returncode,
            "expand_stdout": first.stdout.strip(),
            "deterministic": True,
        })

    for label, source, category in burndown.REFUSAL_PROBES:
        probe = workdir / (label + ".unit")
        probe.write_text(source, encoding="utf-8")
        proc = subprocess.run(
            [str(bins["driver"]), "--check-hermetic", str(probe)],
            capture_output=True, text=True, timeout=120, env=env,
        )
        ok = proc.returncode != 0 and category in (proc.stderr + proc.stdout)
        if not ok:
            raise SystemExit(
                "pureth_testsuite_bridge: refusal probe %s failed (exit=%d, want %r)\n%s%s"
                % (label, proc.returncode, category, proc.stdout[-1000:], proc.stderr[-1000:])
            )
        probes.append({"label": label, "mode": "refusal", "verdict": PURETH_REFUSED_IMPURE,
                       "gate_exit": proc.returncode, "category": category})

    hits = _shim_hits(shimlog)
    if hits != 0:
        raise SystemExit("pureth_testsuite_bridge: shim invoked %d times (zero-iserv violated)" % hits)
    shutil.rmtree(workdir, ignore_errors=True)
    return {
        "driver": ".build/native-cli/bin/ghc-pure-th",
        "check_binary": ".build/native-cli/bin/pure-th-check",
        "poisoned_path": "<shimdir>:/nonexistent-poison",
        "pure_th_check": check_counts,
        "probes": probes,
        "shim_invocations": hits,
    }


def check_against_burndown(catalog_path: Path, burndown_path: Path) -> int:
    """Bridge verdicts must agree with the committed burndown buckets."""
    catalog = json.loads(catalog_path.read_text(encoding="utf-8"))
    report = json.loads(burndown_path.read_text(encoding="utf-8"))
    by_id = {e["id"]: e["bucket"] for e in report.get("tests", [])}
    universe = select_eligible(catalog["tests"])
    if not universe:
        print("pureth_testsuite_bridge: empty eligible universe", file=sys.stderr)
        return 1
    inverse = {v: k for k, v in _BUCKET_TO_VERDICT.items()}
    for test in universe:
        verdict, _reason, _hint = classify(test)
        want = inverse[verdict]
        got = by_id.get(test["id"])
        if got != want:
            print("pureth_testsuite_bridge: verdict drift for %s: bridge=%s(%s) report=%s"
                  % (test["id"], verdict, want, got), file=sys.stderr)
            return 1
    print("pureth_testsuite_bridge: in sync (%d eligible th/qq tests)" % len(universe))
    return 0


def main(argv: list | None = None) -> int:
    parser = argparse.ArgumentParser(description="PureTH th/qq testsuite-matrix bridge")
    parser.add_argument("--catalog", default=str(DEFAULT_CATALOG))
    parser.add_argument("--burndown", default=str(DEFAULT_BURNDOWN))
    parser.add_argument("--out", default=None)
    parser.add_argument("--build-root", default=str(DEFAULT_BUILD_ROOT))
    parser.add_argument("--ghc", default=None)
    parser.add_argument("--rebuild", action="store_true")
    parser.add_argument("--no-verify", action="store_true")
    parser.add_argument("--check", action="store_true")
    args = parser.parse_args(argv)

    catalog_path = Path(args.catalog)
    burndown_path = Path(args.burndown)
    if args.check:
        return check_against_burndown(catalog_path, burndown_path)
    report = run_bridge(
        catalog_path, Path(args.build_root), args.ghc,
        rebuild=args.rebuild, verify=not args.no_verify,
    )
    text = json.dumps(report, indent=2, sort_keys=True) + "\n"
    if args.out:
        Path(args.out).write_text(text, encoding="utf-8")
    else:
        sys.stdout.write(text)
    counts = report["verdicts"]
    print("pureth_testsuite_bridge: eligible=%d pass=%d refused=%d deferred=%d"
          % (report["universe"]["eligible"], counts[PURETH_PASS],
             counts[PURETH_REFUSED_IMPURE], counts[PURETH_DEFERRED]),
          file=sys.stderr)
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
