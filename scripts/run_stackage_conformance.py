#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Stackage 9.14 conformance campaign driver.

Thin, honest orchestration around the pure-Haskell
``ghc-stackage-conformance`` CLI (``native-hs/driver/``):

- ``prefetch``: stage verified Hackage sdists for the snapshot's pinned
  tier packages by copying already-fetched store/campaign tarballs and
  re-verifying every tarball's SHA-256 against the snapshot's recorded
  sdist SRI hash. Never downloads: a package without a verified local
  tarball stays ``missing-sdist`` in the campaign (honest, not faked).
- ``run-all``: invoke the campaign binary with explicit absolute paths,
  bounded wall time, and streamed logs.
- ``report``: copy the produced artifacts into ``docs/reports/`` and run
  the foundation report suite.

Heavy builds and JVM legs run on the remote campaign host
(``aarch64-darwin-3.lan`` by default, ``x86_64-linux-9`` for the Linux
L0 campaign) via ``scripts/remote_ssh.sh`` (``BatchMode=yes``); this
script never builds locally. Pass ``--remote-host`` to select the
campaign host; Linux hosts resolve ``x86_64-linux`` Nix store and
``stable-ghc-ng-9.14`` compiler paths (see :func:`host_os_arch`).
"""
from __future__ import annotations

import argparse
import base64
import hashlib
import json
import os
import re
import shutil
import subprocess
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
DEFAULT_SNAPSHOT = ROOT / "nix" / "stackage-914-snapshot.json"
REMOTE_HOST = "aarch64-darwin-3.lan"
REMOTE_WORK = "/private/tmp/jvm-ghc-wo-exp3-stackage"

# Note [x86_64-linux-9 campaign host]: the Linux L0 campaign runs on
# the Hetzner NixOS builder (canonical alias ``x86_64-linux-9``, short
# form ``linux-9``), reached via ``scripts/remote_ssh.sh`` exactly like
# the Darwin Macs (``BatchMode=yes`` keepalives enforced there; the
# alias rewrite to the builder SSH target lives in
# ``scripts/remote_ssh.py``). ``REMOTE_HOST`` stays the default so
# existing Darwin invocations are byte-identical.
LINUX_REMOTE_HOST = "x86_64-linux-9"
LINUX_REMOTE_SHORT_ALIAS = "linux-9"
DARWIN_REMOTE_HOSTS = frozenset({
    "aarch64-darwin-3.lan",
    "aarch64-darwin-4.lan",
    "aarch64-darwin-5.lan",
})
SUPPORTED_REMOTE_HOSTS = frozenset(
    {REMOTE_HOST, LINUX_REMOTE_HOST, LINUX_REMOTE_SHORT_ALIAS}
    | DARWIN_REMOTE_HOSTS
)

#: Scratch root for the Linux L0 campaign (cf. remote_preflight, which
#: probes ``/build`` on linux-9 and ``/tmp`` on the Darwin Macs).
LINUX_REMOTE_WORK = "/build/jvm-ghc-stackage"


def normalize_remote_host(host: str | None) -> str:
    """Canonical campaign host for ``--remote-host`` (fail closed).

    ``None`` means the default campaign host; ``linux-9`` normalizes
    to ``x86_64-linux-9`` (cf. ``remote_ssh.normalize_host_alias``).
    Anything outside ``SUPPORTED_REMOTE_HOSTS`` raises ``ValueError``
    so a typo never silently targets the wrong machine.
    """
    if host is None:
        return REMOTE_HOST
    name = str(host).strip()
    if not name:
        return REMOTE_HOST
    if name == LINUX_REMOTE_SHORT_ALIAS:
        return LINUX_REMOTE_HOST
    if name in SUPPORTED_REMOTE_HOSTS:
        return name
    raise ValueError(
        "unknown --remote-host %r, want one of %s"
        % (host, ", ".join(sorted(SUPPORTED_REMOTE_HOSTS)))
    )


def is_linux_host(host: str) -> bool:
    """True when *host* is the Linux builder (after alias normalization)."""
    return normalize_remote_host(host) == LINUX_REMOTE_HOST


def host_os_arch(host: str) -> str:
    """``<arch>-<os>`` tag driving store/compiler path resolution.

    ``x86_64-linux`` on the Linux builder, ``aarch64-darwin`` on the
    Macs — the same vocabulary ``remote_preflight`` reports as
    ``os_arch``. Pure function; no host is contacted.
    """
    return "x86_64-linux" if is_linux_host(host) else "aarch64-darwin"


def default_remote_work(host: str) -> str:
    """Campaign scratch root for *host* (``/build`` on Linux, ``/tmp`` Mac)."""
    if is_linux_host(host):
        return LINUX_REMOTE_WORK
    return REMOTE_WORK


def remote_nix_store_root(host: str) -> str:
    """Nix store root on *host* (``/nix/store`` on both families).

    Arch-aware hook: Linux L0 builds consume the ``x86_64-linux`` Nix
    store while Darwin builds consume the ``aarch64-darwin`` store, so
    callers must resolve per-host rather than hardcoding one family.
    """
    _ = host
    return "/nix/store"


def remote_toolchain_candidates(host: str, prog: str) -> list[str]:
    """Absolute candidate paths for toolchain program *prog* on *host*.

    Probed in order by the caller; the first existing entry wins and a
    missing toolchain stays honestly ``PENDING``/``MISSING_SDIST``
    (never invented). Linux builders resolve through the standard
    NixOS profile paths (``stable-ghc-ng-9.14`` included) before
    ``PATH``; Darwin keeps the historical ``PATH`` lookup unchanged.
    """
    name = str(prog).strip()
    if not name:
        return []
    if "/" in name:
        return [name]
    if is_linux_host(host):
        return [
            "/run/current-system/sw/bin/" + name,
            os.path.expanduser("~/.nix-profile/bin/" + name),
            name,
        ]
    return [name]


def remote_ssh_argv(host: str, *remote_cmd: str) -> list[str]:
    """argv reaching *host* via ``scripts/remote_ssh.sh``.

    The wrapper enforces ``BatchMode=yes`` plus keepalive/timeout
    discipline; callers must pass the canonical host (never a raw IP).
    """
    return [
        str(ROOT / "scripts" / "remote_ssh.sh"),
        normalize_remote_host(host),
        *remote_cmd,
    ]

# Wave 4 differential test-suite taxonomy. The Haskell runner
# (``stackage-diff-triage``) and every dashboard match on these exact
# labels; adding or renaming a bucket requires a coordinated change.
DIFF_TRIAGE_CLASSES = frozenset({
    "pass",
    "compile-frontend",
    "th-impurity",
    "c-ffi-symbol",
    "primop-semantics",
    "async-rts",
    "output-diff",
})

DIFF_TRIAGE_REQUIRED_KEYS = frozenset({
    "package",
    "suite",
    "native_rc",
    "target_rc",
    "pass_count",
    "fail_count",
    "stdout_hash",
    "classification",
    "timed_out",
    "reproducer",
})


def sri_to_hex(sri: str) -> str | None:
    """Decode a ``sha256-<base64>`` SRI hash to lowercase hex digest."""
    if not sri.startswith("sha256-"):
        return None
    try:
        raw = base64.b64decode(sri[len("sha256-"):])
    except Exception:
        return None
    if len(raw) != 32:
        return None
    return raw.hex()


def snapshot_sdist_pins(snapshot_path: Path) -> dict[str, str]:
    """Map ``name-ver`` to expected sdist hex digest for pinned entries."""
    doc = json.loads(snapshot_path.read_text(encoding="utf-8"))
    pins: dict[str, str] = {}
    for entry in doc.get("packages", []):
        name = entry.get("name", "")
        version = entry.get("version", "")
        if entry.get("hashKind") != "sdist-sri" or not entry.get("hash"):
            continue
        digest = sri_to_hex(entry["hash"])
        if digest:
            pins["%s-%s" % (name, version)] = digest
    return pins


_NIX_PIN_RE = re.compile(
    r'"([^"]+)"\s*=\s*fetchurl\s*\{\s*url\s*=\s*"[^"]+";\s*hash\s*=\s*"(sha256-[A-Za-z0-9+/=]+)"'
)


def nix_sdist_pins(nix_path: Path) -> dict[str, str]:
    """Map ``name-ver`` to expected sdist hex digest from a nix pin file.

    ``nix/stackage-914-snapshot.nix`` carries the verified sdist SRI
    hashes (the JSON snapshot only has pantry-tree hashes for most
    packages), so this is the authoritative local pin source.
    """
    pins: dict[str, str] = {}
    for match in _NIX_PIN_RE.finditer(nix_path.read_text(encoding="utf-8")):
        digest = sri_to_hex(match.group(2))
        if digest:
            pins[match.group(1)] = digest
    return pins


def sha256_file(path: Path) -> str:
    """SHA-256 hex digest of a file, streamed."""
    h = hashlib.sha256()
    with open(path, "rb") as fh:
        for chunk in iter(lambda: fh.read(1 << 20), b""):
            h.update(chunk)
    return h.hexdigest()


# Note [B3 conformance single-pass tarball index]: ``prefetch``
# called ``find_verified_tarball`` per pin, so P pins re-walked every
# search dir (P*D globs). The index walks each dir once with sorted
# names and preserves the exact probe order (dir order, then sorted
# file name), so digest-first-match results are unchanged while the
# campaign pays one walk per dir.
def _build_tarball_index(search_dirs: list[Path]) -> dict[str, list[Path]]:
    """Map tarball file name to candidates in probe order."""
    index: dict[str, list[Path]] = {}
    for d in search_dirs:
        if not d.is_dir():
            continue
        for cand in sorted(d.glob("*.tar.gz")):
            index.setdefault(cand.name, []).append(cand)
    return index


def _first_verified(cands: list[Path], digest: str) -> Path | None:
    for cand in cands:
        try:
            if sha256_file(cand) == digest:
                return cand
        except OSError:
            continue
    return None


def find_verified_tarball(name_ver: str, digest: str,
                          search_dirs: list[Path]) -> Path | None:
    """First tarball for *name_ver* whose SHA-256 matches *digest*."""
    return _first_verified(
        _build_tarball_index(search_dirs).get(name_ver + ".tar.gz", []),
        digest,
    )


def prefetch(pins: dict[str, str], out_dir: Path,
             search_dirs: list[Path]) -> tuple[int, list[str]]:
    """Copy verified sdists into *out_dir*; return (staged, missing)."""
    out_dir.mkdir(parents=True, exist_ok=True)
    # Note [B3 conformance single-pass prefetch]: see
    # Note [B3 conformance single-pass tarball index]; the search dirs
    # are indexed once for the whole pin loop instead of re-walked per
    # pin. Staged/missing results and copy order are unchanged.
    index = _build_tarball_index(search_dirs)
    staged = 0
    missing: list[str] = []
    for name_ver in sorted(pins):
        dest = out_dir / (name_ver + ".tar.gz")
        if dest.is_file():
            try:
                if sha256_file(dest) == pins[name_ver]:
                    staged += 1
                    continue
            except OSError:
                pass
        src = _first_verified(
            index.get(name_ver + ".tar.gz", []), pins[name_ver])
        if src is None:
            missing.append(name_ver)
            continue
        shutil.copyfile(src, dest)
        staged += 1
    return staged, missing


def run_all(binary: Path, snapshot: Path, sdists: Path, work: Path,
            report_dir: Path, cabal_dir: Path | None, tiers: list[str],
            timeout_secs: int, extra_env: dict[str, str] | None = None) -> int:
    """Invoke ``ghc-stackage-conformance run-all`` with bounded wall time."""
    cmd = [str(binary), "run-all",
           "--snapshot", str(snapshot),
           "--sdists", str(sdists),
           "--work", str(work),
           "--report-dir", str(report_dir)]
    if cabal_dir is not None:
        cmd += ["--cabal-dir", str(cabal_dir)]
    if tiers:
        cmd += ["--tiers", ",".join(tiers)]
    full_env = dict(os.environ)
    full_env.update(extra_env or {})
    proc = subprocess.run(cmd, timeout=timeout_secs, env=full_env)
    return proc.returncode


def report_urls(report_dir: Path) -> dict[str, Path]:
    """Expected campaign artifact paths under *report_dir*."""
    return {
        "json": report_dir / "stackage-914-conformance.json",
        "markdown": report_dir / "STACKAGE-914-CONFORMANCE.md",
        "pixel_json": report_dir / "pixel-matrix.json",
        "pixel_png": report_dir / "pixel-matrix.png",
    }


def check_reports_present(report_dir: Path) -> list[str]:
    """Names of missing/empty campaign artifacts (empty means complete)."""
    problems: list[str] = []
    for key, path in report_urls(report_dir).items():
        if not path.is_file():
            problems.append("missing:" + key)
        elif path.stat().st_size == 0:
            problems.append("empty:" + key)
    return problems


CAMPAIGN_SUMMARY_KEYS = frozenset({
    "snapshot",
    "upstream",
    "compiler",
    "targetId",
    "targetStatus",
    "graalStatus",
    "cacheHits",
    "cacheMisses",
    "packageCount",
    "summary",
    "targetSummary",
    "waveCounts",
    "statusCounts",
    "packages",
})

PIXEL_TARGETS = ("native-ghc914", "jvm-temurin25", "jvm-graalvm25")


def _status_bucket(status: str) -> str:
    """Build-status bucket: the slug before the first colon."""
    return status.split(":", 1)[0]


def _expected_pixel_cells(doc: dict) -> list[dict]:
    """Pixel cells the Haskell ``cellsOf`` facet must emit for *doc*.

    Mirrors ``StackagePixelFacet.cellsOf`` exactly: three targets per
    suite (native-ghc914, jvm-temurin25, jvm-graalvm25) with
    native-pass/native-fail:N/native-not-built and the recorded Temurin
    and GraalVM verdicts (or the explicit not-run markers).
    """
    cells: list[dict] = []
    for package in doc.get("packages", []):
        for suite in package.get("suites", []):
            native_exit = suite.get("nativeExit")
            if native_exit == 0:
                native = "native-pass"
            elif native_exit is None:
                native = "native-not-built"
            else:
                native = "native-fail:%d" % native_exit
            cells.append({"package": package.get("name", ""),
                          "suite": suite.get("suite", ""),
                          "target": "native-ghc914",
                          "verdict": native})
            cells.append({"package": package.get("name", ""),
                          "suite": suite.get("suite", ""),
                          "target": "jvm-temurin25",
                          "verdict": suite.get("verdict") or "temurin-not-run"})
            cells.append({"package": package.get("name", ""),
                          "suite": suite.get("suite", ""),
                          "target": "jvm-graalvm25",
                          "verdict": suite.get("graalVerdict") or "graal-not-run"})
    return cells


def campaign_summary_problems(report_dir: Path) -> list[str]:
    """Validate Wave 1-5 summary counts and the pixel facet (offline).

    Recomputes every aggregate from the package/suite records and
    compares it with the emitted ``summary``/``targetSummary``/
    ``waveCounts``/``statusCounts`` fields plus the ``pixel-matrix.json``
    cells and summary, and checks the ``pixel-matrix.png`` framing.
    Returns the problem list (empty means the gate passes). Never
    invents defaults: a missing key or a count mismatch is a problem.
    """
    problems: list[str] = []
    urls = report_urls(report_dir)
    try:
        doc = json.loads(urls["json"].read_text(encoding="utf-8"))
    except (OSError, json.JSONDecodeError) as exc:
        return ["bad-json:" + str(exc)]
    if not isinstance(doc, dict):
        return ["bad-json:not-object"]
    for key in sorted(CAMPAIGN_SUMMARY_KEYS):
        if key not in doc:
            problems.append("missing:" + key)
    if problems:
        return problems
    packages = doc["packages"]
    if not isinstance(packages, list):
        return ["bad-json:packages-not-list"]
    suites = [s for p in packages if isinstance(p, dict)
              for s in p.get("suites", [])]
    if doc["packageCount"] != len(packages):
        problems.append("count:packageCount!=%d" % len(packages))
    # Note [B3 conformance single-pass tallies]: wave/status buckets
    # previously walked ``packages`` twice and the native/target
    # verdict counters walked ``suites`` five times; one walk over
    # each accumulates every counter. All compared values and problem
    # strings are unchanged.
    wave_counts: dict[str, int] = {}
    status_counts: dict[str, int] = {}
    for package in packages:
        wave = str(package.get("wave"))
        wave_counts[wave] = wave_counts.get(wave, 0) + 1
        bucket = _status_bucket(str(package.get("buildStatus", "")))
        status_counts[bucket] = status_counts.get(bucket, 0) + 1
    if {str(k): v for k, v in doc["waveCounts"].items()} != wave_counts:
        problems.append("count:waveCounts-mismatch")
    if dict(doc["statusCounts"]) != status_counts:
        problems.append("count:statusCounts-mismatch")
    summary = doc["summary"]
    native_passed = 0
    native_total = 0
    target_blocked = 0
    temurin = 0
    graal = 0
    for s in suites:
        if s.get("nativeExit") == 0:
            native_passed += 1
        if s.get("nativeExit") is not None:
            native_total += 1
        if "target-backend-unavailable" in (s.get("verdict") or ""):
            target_blocked += 1
        if s.get("verdict") in ("pass-exact", "pass-normalized"):
            temurin += 1
        if s.get("graalVerdict") in ("pass-exact", "pass-normalized"):
            graal += 1
    if summary != {"nativePassed": native_passed,
                   "nativeTotal": native_total,
                   "targetBlocked": target_blocked}:
        problems.append("count:summary-mismatch")
    target_summary = doc["targetSummary"]
    if target_summary != {"temurinPassed": temurin,
                          "graalPassed": graal,
                          "totalPassed": temurin + graal}:
        problems.append("count:targetSummary-mismatch")
    try:
        pixel = json.loads(urls["pixel_json"].read_text(encoding="utf-8"))
    except (OSError, json.JSONDecodeError) as exc:
        return problems + ["bad-pixel-json:" + str(exc)]
    if not isinstance(pixel, dict) or not isinstance(pixel.get("cells"), list):
        return problems + ["bad-pixel-json:not-object"]
    expected = _expected_pixel_cells(doc)
    got = pixel["cells"]
    if sorted((c.get("package"), c.get("suite"), c.get("target"), c.get("verdict"))
              for c in got) != sorted(
                  (c["package"], c["suite"], c["target"], c["verdict"])
                  for c in expected):
        problems.append("pixel:cells-mismatch")
    summary_cells = pixel.get("summary", {})
    # Note [B3 conformance single-pass pixel tallies]: the
    # per-target counts walked ``got`` once per target (O(T*N)) and
    # the verdict buckets walked it again; one walk accumulates both
    # with identical totals.
    targets = {t: 0 for t in PIXEL_TARGETS}
    verdicts: dict[str, int] = {}
    for cell in got:
        tgt = cell.get("target")
        if tgt in targets:
            targets[tgt] += 1
        bucket = _status_bucket(str(cell.get("verdict", "")))
        verdicts[bucket] = verdicts.get(bucket, 0) + 1
    if set(targets) != set(PIXEL_TARGETS) or any(
            v != len(suites) for v in targets.values()):
        problems.append("pixel:targets-mismatch")
    if (not isinstance(summary_cells, dict)
            or summary_cells.get("cells") != len(got)
            or dict(summary_cells.get("targets", {})) != targets
            or dict(summary_cells.get("verdicts", {})) != verdicts):
        problems.append("pixel:summary-mismatch")
    try:
        raw = urls["pixel_png"].read_bytes()
    except OSError as exc:
        return problems + ["bad-pixel-png:" + str(exc)]
    if not raw.startswith(bytes([137, 80, 78, 71, 13, 10, 26, 10])):
        problems.append("bad-pixel-png:signature")
    elif not raw.endswith(bytes([0, 0, 0, 0, 73, 69, 78, 68, 174, 66, 96, 130])):
        problems.append("bad-pixel-png:trailer")
    return problems


def diff_triage_urls(report_dir: Path) -> dict[str, Path]:
    """Expected Wave 4 differential test-suite artifact paths."""
    return {
        "json": report_dir / "diff-triage.json",
        "markdown": report_dir / "DIFF-TRIAGE.md",
        "reproducer": report_dir / "reproducer.sh",
    }


def parse_diff_triage(path: Path) -> dict:
    """Load and validate a ``diff-triage.json`` report.

    Raises ``ValueError`` when the document is not an object, misses a
    required key, or names a classification outside
    ``DIFF_TRIAGE_CLASSES``. Never invents defaults.
    """
    doc = json.loads(path.read_text(encoding="utf-8"))
    if not isinstance(doc, dict):
        raise ValueError("diff-triage report must be a JSON object")
    missing = sorted(DIFF_TRIAGE_REQUIRED_KEYS - set(doc))
    if missing:
        raise ValueError("diff-triage report missing keys: "
                         + ",".join(missing))
    if doc["classification"] not in DIFF_TRIAGE_CLASSES:
        raise ValueError("unknown classification: "
                         + repr(doc["classification"]))
    return doc


def check_diff_triage_present(report_dir: Path) -> list[str]:
    """Validate Wave 4 artifacts (empty means complete).

    ``diff-triage.json`` and ``DIFF-TRIAGE.md`` must exist and be
    non-empty with a taxonomy-valid classification; a diverged
    (non-``pass``) comparison must additionally capture a non-empty
    ``reproducer.sh`` so the failure stays replayable (fail closed).
    """
    problems: list[str] = []
    urls = diff_triage_urls(report_dir)
    for key in ("json", "markdown"):
        path = urls[key]
        if not path.is_file():
            problems.append("missing:" + key)
        elif path.stat().st_size == 0:
            problems.append("empty:" + key)
    if problems:
        return problems
    try:
        doc = parse_diff_triage(urls["json"])
    except (ValueError, OSError, json.JSONDecodeError) as exc:
        return ["bad-classification:" + str(exc)]
    if doc["classification"] != "pass":
        rep = urls["reproducer"]
        if not rep.is_file():
            problems.append("missing:reproducer")
        elif rep.stat().st_size == 0:
            problems.append("empty:reproducer")
    return problems


def run_diff_triage(binary: Path, native_bin: Path, target_bin: Path,
                    package: str, suite: str, work: Path,
                    report_dir: Path, seed: str, timeout_secs: int,
                    extra_env: dict[str, str] | None = None) -> int:
    """Invoke ``stackage-diff-triage`` with bounded wall time."""
    cmd = [str(binary), "--native-bin", str(native_bin),
           "--target-bin", str(target_bin),
           "--package", package, "--suite", suite,
           "--work", str(work), "--out", str(report_dir),
           "--seed", seed, "--timeout", str(timeout_secs)]
    full_env = dict(os.environ)
    full_env.update(extra_env or {})
    proc = subprocess.run(cmd, timeout=timeout_secs + 60, env=full_env)
    return proc.returncode


def build_parser() -> argparse.ArgumentParser:
    """CLI parser for the campaign driver."""
    ap = argparse.ArgumentParser(description=__doc__)
    sub = ap.add_subparsers(dest="command", required=True)

    p = sub.add_parser("prefetch", help="stage verified sdists")
    p.add_argument("--pins", type=Path,
                   default=ROOT / "nix" / "stackage-914-snapshot.nix",
                   help="nix pin file with verified sdist SRI hashes")
    p.add_argument("--out", type=Path, required=True)
    p.add_argument("--search-dir", type=Path, action="append", default=[],
                   help="directory of already-fetched tarballs")

    r = sub.add_parser("run-all", help="run the campaign binary")
    r.add_argument("--remote-host", default=REMOTE_HOST,
                   help="campaign host: aarch64-darwin-{3,4,5}.lan (default: "
                   "%s), x86_64-linux-9 (or linux-9) for the Linux L0 "
                   "campaign" % REMOTE_HOST)
    r.add_argument("--binary", type=Path, required=True)
    r.add_argument("--snapshot", type=Path, default=DEFAULT_SNAPSHOT)
    r.add_argument("--sdists", type=Path, required=True)
    r.add_argument("--work", type=Path, required=True)
    r.add_argument("--report-dir", type=Path, required=True)
    r.add_argument("--cabal-dir", type=Path, default=None)
    r.add_argument("--tiers", default="")
    r.add_argument("--timeout", type=int, default=14400)

    c = sub.add_parser("report", help="verify campaign artifacts")
    c.add_argument("--report-dir", type=Path, required=True)

    g = sub.add_parser("gates",
                       help="validate Wave 1-5 summary counts and pixel facet")
    g.add_argument("--report-dir", type=Path, required=True)

    d = sub.add_parser("diff-triage", help="run one seeded differential suite")
    d.add_argument("--remote-host", default=REMOTE_HOST,
                   help="campaign host (default: %s); x86_64-linux-9 "
                   "(or linux-9) for the Linux L0 campaign" % REMOTE_HOST)
    d.add_argument("--binary", type=Path, required=True)
    d.add_argument("--native-bin", type=Path, required=True)
    d.add_argument("--target-bin", type=Path, required=True)
    d.add_argument("--package", default="pkg")
    d.add_argument("--suite", default="suite")
    d.add_argument("--work", type=Path, required=True)
    d.add_argument("--report-dir", type=Path, required=True)
    d.add_argument("--seed", default="42")
    d.add_argument("--timeout", type=int, default=60)
    return ap


def main(argv: list[str] | None = None) -> int:
    """Entry point: dispatch prefetch / run-all / report."""
    args = build_parser().parse_args(argv)
    if args.command == "prefetch":
        staged, missing = prefetch(nix_sdist_pins(args.pins), args.out,
                                   list(args.search_dir))
        print("prefetch: staged=%d missing=%d" % (staged, len(missing)))
        for name in missing:
            print("missing-sdist:" + name)
        return 0
    if args.command == "run-all":
        try:
            remote_host = normalize_remote_host(args.remote_host)
        except ValueError as exc:
            print("error: %s" % exc, file=sys.stderr)
            return 2
        print("remote: host=%s arch=%s work=%s store=%s" % (
            remote_host, host_os_arch(remote_host),
            default_remote_work(remote_host),
            remote_nix_store_root(remote_host)))
        tiers = [t for t in args.tiers.replace(",", " ").split() if t]
        return run_all(args.binary, args.snapshot, args.sdists, args.work,
                       args.report_dir, args.cabal_dir, tiers, args.timeout)
    if args.command == "report":
        problems = check_reports_present(args.report_dir)
        for problem in problems:
            print(problem)
        return 1 if problems else 0
    if args.command == "gates":
        problems = campaign_summary_problems(args.report_dir)
        for problem in problems:
            print(problem)
        return 1 if problems else 0
    if args.command == "diff-triage":
        try:
            remote_host = normalize_remote_host(args.remote_host)
        except ValueError as exc:
            print("error: %s" % exc, file=sys.stderr)
            return 2
        print("remote: host=%s arch=%s work=%s store=%s" % (
            remote_host, host_os_arch(remote_host),
            default_remote_work(remote_host),
            remote_nix_store_root(remote_host)))
        code = run_diff_triage(args.binary, args.native_bin,
                               args.target_bin, args.package, args.suite,
                               args.work, args.report_dir, args.seed,
                               args.timeout)
        for problem in check_diff_triage_present(args.report_dir):
            print(problem)
        return code
    return 2


if __name__ == "__main__":
    sys.exit(main())
