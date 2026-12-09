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
#: Native GHC installed on the Linux-9 builder (``/build`` scratch
#: toolchain, cf. the offline ``/build/cabal-store``): the stock
#: variant resolves ``ghc`` here before falling back to PATH.
LINUX9_NATIVE_GHC_BIN = "/build/linux9-native-ghc/bin/ghc"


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


def linux9_native_ghc_bin(host: str, prog: str = "ghc") -> str | None:
    """Linux-9 native toolchain path for *prog* (``None`` off linux-9).

    Pure path construction: ``/build/linux9-native-ghc/bin/<prog>`` on
    the canonical Linux builder, ``None`` everywhere else so Darwin
    lookups stay exactly the historical ``PATH`` lookup.
    """
    name = str(prog).strip()
    if not name or "/" in name:
        return None
    if not is_linux_host(host):
        return None
    return "/build/linux9-native-ghc/bin/" + name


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
        candidates = [
            "/run/current-system/sw/bin/" + name,
            os.path.expanduser("~/.nix-profile/bin/" + name),
        ]
        native = linux9_native_ghc_bin(host, name) if name == "ghc" else None
        if native is not None:
            candidates.append(native)
        candidates.append(name)
        return candidates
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


# ---------------------------------------------------------------------------
# w258-15: Stackage L0..L3 live execution driver for ``x86_64-linux-9``.
#
# Note [w258 linux9 L0 live driver]: the ``linux9-l0`` subcommand plans
# and executes the live L0 campaign on the canonical Linux builder via
# ``scripts/remote_ssh.sh`` (``BatchMode=yes``; never builds locally),
# restricted to the canonical ``VARIANT_ORDER`` subset
# (``temurin-jar``, ``graal-jar``, ``ghc-ng-ncg``, ``stock``), and emits
# a matrix-schema receipt that ``scripts/ingest_stackage_results.py``
# accepts verbatim (same ``tool``/``schema``/``tool_version`` identity,
# canonical variant/layer tags, ``remote_host``/``remote_arch``
# provenance). ``.pkg-cas`` epoch invalidation (``INV-COMP-008``) is
# enforced on every cached receipt: a cached file whose
# ``pkg_cas_epoch`` differs from the current compiler/RTS/codegen/
# CAS-schema fingerprint is stale and is never served (fail closed);
# ``--force-refresh`` quarantines the stale file and re-emits fresh.
# ---------------------------------------------------------------------------

#: Canonical Linux campaign host for the L0..L3 live execution driver.
W258_LINUX_HOST = "x86_64-linux-9"
#: Default campaign layer for the live driver (L1..L3 via ``--layer``).
W258_LAYER_DEFAULT = "L0"
#: Requested live-driver variants; always re-ordered into canonical
#: ``VARIANT_ORDER`` before planning or emission (never argparse order).
W258_WANTED_VARIANTS = frozenset({
    "temurin-jar", "graal-jar", "ghc-ng-ncg", "stock",
})
#: Remote receipt path (relative to the host scratch root) written by
#: the remote matrix run and fetched home with ``--rsync``.
W258_REMOTE_RECEIPT_NAME = "w258-l0-receipt.json"
#: Checkout on the builder the remote matrix slice runs from. The remote
#: home directory carries no repo, and bare ``python3`` is absent from
#: the default PATH, so the slice runs inside the checkout's offline Nix
#: dev shell (``nix develop --offline``) via absolute script paths.
W258_REMOTE_CHECKOUT = "/build/jvm-ghc-linux9-clean"

#: INV-COMP-008 epoch components: pinned source files whose bytes define
#: the ``.pkg-cas`` cache epoch (compiler/RTS/codegen/CAS-schema SHAs).
#: An unreadable file contributes a stable ``absent:<rel>`` marker so the
#: epoch stays deterministic while still changing when the file appears.
PKG_CAS_EPOCH_COMPONENTS: dict[str, list[str]] = {
    "compiler": ["scripts/compiler_variants.py"],
    "rts": ["scripts/run_stackage_conformance.py"],
    "codegen": ["scripts/run_stackage_matrix.py"],
    "cas-schema": ["scripts/ingest_stackage_results.py"],
}
EPOCH_DIGEST_LEN = 12

try:
    from scripts.compiler_variants import VARIANT_ORDER as _VARIANT_ORDER
except ImportError:  # direct ``scripts/`` execution puts helpers on sys.path
    try:
        from compiler_variants import VARIANT_ORDER as _VARIANT_ORDER  # type: ignore[no-redef]
    except ImportError:
        _VARIANT_ORDER = ()


def _ensure_scripts_on_path() -> None:
    """Make sibling ``scripts/`` helpers importable (direct execution)."""
    scripts_dir = str(ROOT / "scripts")
    if scripts_dir not in sys.path:
        sys.path.insert(0, scripts_dir)


def _load_matrix_driver():
    """Import ``run_stackage_matrix`` (fail closed when unavailable)."""
    try:
        from scripts import run_stackage_matrix as matrix  # type: ignore[no-redef]
        return matrix
    except ImportError:
        pass
    _ensure_scripts_on_path()
    try:
        import run_stackage_matrix as matrix  # type: ignore[no-redef]
        return matrix
    except ImportError as exc:
        raise ValueError(
            "run_stackage_matrix driver unavailable: %s" % (exc,)
        )


def _load_ingest_gate():
    """Import ``ingest_stackage_results`` (fail closed when unavailable)."""
    try:
        from scripts import ingest_stackage_results as ingest  # type: ignore[no-redef]
        return ingest
    except ImportError:
        pass
    _ensure_scripts_on_path()
    try:
        import ingest_stackage_results as ingest  # type: ignore[no-redef]
        return ingest
    except ImportError as exc:
        raise ValueError(
            "ingest_stackage_results gate unavailable: %s" % (exc,)
        )


def canonical_w258_variants() -> list[str]:
    """Canonical live-driver variants in ``VARIANT_ORDER`` order.

    Fail closed (``ValueError``) when the variant registry is
    unavailable: emitting a receipt with guessed variant keys would
    never pass the ingest gate.
    """
    if not _VARIANT_ORDER:
        raise ValueError("compiler_variants.VARIANT_ORDER unavailable")
    return [k for k in _VARIANT_ORDER if k in W258_WANTED_VARIANTS]


def parse_target_variants(raw_values: list[str]) -> list[str]:
    """Validate ``--target-variant`` (repeatable, comma-splittable).

    Returns the requested keys in canonical ``VARIANT_ORDER`` order.
    Empty input means the canonical driver subset. Unknown, empty, or
    duplicated keys raise ``ValueError`` (fail closed, never silently
    dropped or reordered by CLI spelling).
    """
    if not _VARIANT_ORDER:
        raise ValueError("compiler_variants.VARIANT_ORDER unavailable")
    order = {k: i for i, k in enumerate(_VARIANT_ORDER)}
    seen: dict[str, None] = {}
    requested: list[str] = []
    for raw in raw_values:
        for token in str(raw).split(","):
            key = token.strip()
            if not key:
                continue
            if key not in order:
                raise ValueError(
                    "unknown --target-variant %r, want one of %s"
                    % (key, ", ".join(_VARIANT_ORDER))
                )
            if key in seen:
                raise ValueError("duplicate --target-variant %r" % (key,))
            seen[key] = None
            requested.append(key)
    if not requested:
        return canonical_w258_variants()
    return sorted(requested, key=lambda k: order[k])


def parse_w258_layer(raw: str | None) -> str:
    """Validate the live-driver ``--layer`` (fail closed)."""
    name = (raw or "").strip() or W258_LAYER_DEFAULT
    matrix = _load_matrix_driver()
    if name not in matrix.STACKAGE_LAYERS:
        raise ValueError(
            "bad --layer %r, want one of %s"
            % (raw, ", ".join(matrix.LAYER_ORDER))
        )
    return name


def resolve_w258_host(remote_host: str | None, linux9: bool) -> str:
    """Resolve the live-driver campaign host (fail closed).

    ``--linux9`` pins the canonical ``x86_64-linux-9`` builder; combining
    it with a non-Linux ``--remote-host`` is a contradiction and is
    refused rather than silently picked apart.
    """
    host = normalize_remote_host(
        remote_host if remote_host is not None else W258_LINUX_HOST)
    if linux9 and host != LINUX_REMOTE_HOST:
        raise ValueError(
            "--linux9 selects %r but --remote-host names %r; refusing"
            % (LINUX_REMOTE_HOST, remote_host)
        )
    if host not in (LINUX_REMOTE_HOST, LINUX_REMOTE_SHORT_ALIAS,
                    REMOTE_HOST, *DARWIN_REMOTE_HOSTS):
        raise ValueError("unknown --remote-host %r" % (remote_host,))
    return normalize_remote_host(host)


def parse_package_pin(raw: str) -> tuple[str, str]:
    """Parse one ``--package name==version`` pin (fail closed)."""
    text = str(raw).strip()
    if "==" not in text:
        raise ValueError(
            "bad --package %r, want name==version" % (raw,)
        )
    name, version = text.split("==", 1)
    if not name.strip() or not version.strip():
        raise ValueError(
            "bad --package %r, want name==version" % (raw,)
        )
    return name.strip(), version.strip()


def load_package_pins(packages_file: Path | None,
                      package_args: list[str]) -> list[tuple[str, str]]:
    """Collect ``(name, version)`` pins from ``--packages-file``/``--package``."""
    pins: list[tuple[str, str]] = []
    if packages_file is not None:
        try:
            doc = json.loads(packages_file.read_text(encoding="utf-8"))
        except (OSError, ValueError) as exc:
            raise ValueError(
                "cannot load --packages-file %s: %s" % (packages_file, exc)
            )
        entries = doc if isinstance(doc, list) else doc.get("packages")
        if not isinstance(entries, list):
            raise ValueError(
                "--packages-file %s has no package list" % (packages_file,)
            )
        for entry in entries:
            if not isinstance(entry, dict):
                raise ValueError(
                    "--packages-file %s has a non-object entry" % (packages_file,)
                )
            name = entry.get("name")
            version = entry.get("version")
            if not isinstance(name, str) or not name.strip():
                raise ValueError(
                    "--packages-file %s has an entry without a name"
                    % (packages_file,)
                )
            pins.append((name.strip(), str(version).strip()
                         if isinstance(version, str) and version.strip()
                         else "unknown"))
    for raw in package_args:
        pins.append(parse_package_pin(raw))
    return pins


def default_l0_package_pins() -> list[tuple[str, str]]:
    """L0 pins from the pinned smoke set (best effort; ``[]`` when unknown)."""
    try:
        matrix = _load_matrix_driver()
        smoke = matrix.load_smoke_set(ROOT)
    except (ValueError, SystemExit, OSError):
        return []
    pins: list[tuple[str, str]] = []
    for pkg in smoke:
        if not isinstance(pkg, dict):
            continue
        try:
            layer = matrix.layer_of(pkg)
        except (AttributeError, ValueError):
            layer = "L0"
        if layer != W258_LAYER_DEFAULT:
            continue
        name = pkg.get("name")
        if isinstance(name, str) and name.strip():
            pins.append((name.strip(), str(pkg.get("version", "unknown"))))
    return pins


def _component_digest(rel_paths: list[str], root: Path) -> str:
    """12-hex digest of pinned component file bytes (INV-COMP-008)."""
    h = hashlib.sha256()
    for rel in sorted(rel_paths):
        try:
            blob = (Path(root) / rel).read_bytes()
        except OSError:
            blob = ("absent:" + rel).encode("utf-8")
        h.update(len(blob).to_bytes(8, "big"))
        h.update(blob)
    return h.hexdigest()[:EPOCH_DIGEST_LEN]


def compute_pkg_cas_epoch(root: Path = ROOT) -> dict[str, str]:
    """Current ``{component: 12-hex-digest}`` ``.pkg-cas`` epoch.

    Pure function of the pinned compiler/RTS/codegen/CAS-schema source
    bytes; any drift in those files changes the epoch so stale cached
    package receipts deterministically miss instead of being served.
    """
    base = Path(root)
    return {
        component: _component_digest(paths, base)
        for component, paths in PKG_CAS_EPOCH_COMPONENTS.items()
    }


def epoch_fingerprint(epoch: dict[str, str]) -> str:
    """Canonical short fingerprint string for one epoch mapping."""
    return "-".join("%s=%s" % (k, epoch[k]) for k in sorted(epoch))


def cached_receipt_epoch_problems(path: Path,
                                   current_epoch: dict[str, str]) -> list[str]:
    """Fail-closed freshness gate for one cached receipt file.

    ``[]`` means the cached file carries exactly ``current_epoch`` and
    may be merged; any read error, non-object payload, missing epoch,
    or epoch drift is a problem (stale receipts are never served).
    """
    try:
        doc = json.loads(path.read_text(encoding="utf-8"))
    except (OSError, ValueError) as exc:
        return ["unreadable-cached-receipt:%s:%s" % (path, exc)]
    if not isinstance(doc, dict):
        return ["bad-cached-receipt:%s:not-an-object" % (path,)]
    cached = doc.get("pkg_cas_epoch")
    if not isinstance(cached, dict) or cached != current_epoch:
        return [
            "stale-pkg-cas-epoch:%s: cached epoch %s != current %s; "
            "refusing to serve stale receipts (re-emit with "
            "--force-refresh)" % (path, cached, epoch_fingerprint(current_epoch))
        ]
    return []


def find_stale_cached_receipts(pkg_cas_dir: Path,
                               current_epoch: dict[str, str]
                               ) -> tuple[list[Path], list[Path]]:
    """Split ``*.json`` cache entries into ``(fresh, stale)`` by epoch.

    Files that fail to parse count as stale (never served blind).
    """
    fresh: list[Path] = []
    stale: list[Path] = []
    if not pkg_cas_dir.is_dir():
        return fresh, stale
    for cand in sorted(pkg_cas_dir.glob("*.json")):
        if cached_receipt_epoch_problems(cand, current_epoch):
            stale.append(cand)
        else:
            fresh.append(cand)
    return fresh, stale


def quarantine_stale_receipts(stale: list[Path],
                              current_epoch: dict[str, str]) -> list[Path]:
    """Rename stale cache files aside (never silently deleted)."""
    moved: list[Path] = []
    for path in stale:
        dest = path.with_name(
            "%s.stale-%s.json" % (path.stem, epoch_fingerprint(current_epoch).replace("=", "-")[:32])
        )
        path.rename(dest)
        moved.append(dest)
    return moved


def make_w258_pending_cell(name: str, version: str,
                           variant: str, layer: str) -> dict:
    """Honest unexecuted (``PENDING``/``UNRUN``) matrix cell.

    Mirrors the ``run_shard`` unexecuted shape so the ingest
    digest/probe/differential gates accept it verbatim: no fresh suites,
    no invented provenance, no fabricated differential verdict.
    """
    return {
        "package": name,
        "version": version,
        "variant": variant,
        "wave": 0,
        "profile": "unknown",
        "layer": layer,
        "status": "PENDING",
        "exit_code": None,
        "timed_out": False,
        "build": {
            "command": [],
            "exit_code": None,
            "timed_out": False,
            "stdout": "",
            "stderr": "",
        },
        "suites": [],
        "telemetry": {
            "wall_seconds": None,
            "peak_rss_mb": None,
            "avg_cpu_pct": None,
            "peak_cpu_pct": None,
            "samples": [],
            "truncated": False,
        },
        "test_telemetry": {
            "wall_seconds": None,
            "peak_rss_mb": None,
            "avg_cpu_pct": None,
            "peak_cpu_pct": None,
            "samples": [],
            "truncated": False,
        },
        "compile_wall_s": None,
        "compile_cpu_s": None,
        "compile_peak_rss_mb": None,
        "test_suite_rc": None,
        "test_suite_passed": 0,
        "test_suite_failed": 0,
        "test_suite_stdout_sha256": None,
        "diff_vs_stock": "UNRUN",
        "compiler_bin": None,
        "compiler_version": None,
        "commit": None,
        "host": None,
        "products": [],
        "artifact_bytes": 0,
        "meta": {},
        "note": "planned by run_stackage_conformance linux9-l0; not yet executed",
    }


_W258_EXECUTED_RANK = {"PASS": 4, "FAIL": 3, "BLOCKED": 2, "MISSING_SDIST": 1}


def _merge_w258_cells(old_cells: dict, new_cells: dict) -> dict:
    """Additive merge: executed records outrank ``PENDING`` (deterministic)."""
    merged = dict(old_cells)
    for key in sorted(new_cells):
        cell = new_cells[key]
        if key not in merged or merged[key] == cell:
            merged[key] = cell
            continue
        old_rank = _W258_EXECUTED_RANK.get(str(merged[key].get("status")), 0)
        new_rank = _W258_EXECUTED_RANK.get(str(cell.get("status")), 0)
        if new_rank > old_rank:
            merged[key] = cell
    return {k: merged[k] for k in sorted(merged)}


def build_w258_receipt(*, packages: list[tuple[str, str]],
                       variants: list[str], host: str, layer: str,
                       epoch: dict[str, str]) -> dict:
    """Build the matrix-schema live-driver receipt (fail closed).

    Identity (``tool``/``schema``/``tool_version``) is taken from the
    real matrix driver, never guessed, so the ingest gate accepts the
    document verbatim. Empty package lists, unknown variants, layers,
    or hosts raise ``ValueError``.
    """
    matrix = _load_matrix_driver()
    if not packages:
        raise ValueError("no packages selected for the live campaign")
    for variant in variants:
        if variant not in matrix._VARIANT_ORDER_SET:
            raise ValueError("foreign receipt variant %r" % (variant,))
    if layer not in matrix.STACKAGE_LAYERS:
        raise ValueError("non-canonical cell layer %r" % (layer,))
    canonical_host = normalize_remote_host(host)
    cells: dict[str, dict] = {}
    for name, version in sorted(set(packages)):
        for variant in variants:
            key = "%s\0%s" % (name, variant)
            cells[key] = make_w258_pending_cell(name, version, variant, layer)
    counts = {s: 0 for s in matrix.CELL_STATUSES}
    for cell in cells.values():
        status = str(cell.get("status", "PENDING"))
        counts[status] = counts.get(status, 0) + 1
    return {
        "schema": matrix.SCHEMA,
        "tool": matrix.TOOL,
        "tool_version": matrix.TOOL_VERSION,
        "shard": "linux9-l0-plan",
        "packages": sorted({name for name, _ in packages}),
        "variants": list(variants),
        "layer": layer,
        "cells": cells,
        "summary": {
            "cells_total": len(cells),
            "status_counts": counts,
            "conflicts_resolved": 0,
        },
        "remote_host": canonical_host,
        "remote_arch": matrix.host_os_arch(canonical_host),
        "pkg_cas_epoch": dict(epoch),
        "pkg_cas_epoch_fingerprint": epoch_fingerprint(epoch),
        "epoch_sha256": hashlib.sha256(
            epoch_fingerprint(epoch).encode("utf-8")).hexdigest(),
    }


def verify_w258_receipt(doc: dict, *, expected_host: str,
                        expected_layer: str,
                        expected_epoch: dict[str, str] | None = None
                        ) -> list[str]:
    """Run the ingest fail-closed gates over one driver receipt.

    With *expected_epoch* given, the exact ``INV-COMP-008`` epoch gate
    (document epoch/fingerprint/sha256 pin) runs first and a drifted
    receipt never reaches the ingest checks.
    """
    if expected_epoch is not None:
        matrix = _load_matrix_driver()
        problems = matrix.ingest_epoch_problems(
            doc, expected_epoch=expected_epoch)
        if problems:
            return problems
    ingest = _load_ingest_gate()
    return ingest.check_receipt(
        doc, expected_host=expected_host, expected_layer=expected_layer
    )


def ingest_w258_into_summary(doc: dict, target: Path, *,
                             epoch: dict[str, str],
                             expected_host: str,
                             expected_layer: str,
                             receipts: list[str] | None = None
                             ) -> list[str]:
    """Ingest *doc* into the summary at *target* (``[]`` = written).

    Delegates to the matrix driver's fail-closed ingest (exact epoch
    plus the real ``ingest_stackage_results`` gates); a refusal leaves
    *target* untouched and is reported as a problem string.
    """
    matrix = _load_matrix_driver()
    try:
        matrix.ingest_docs_into_summary(
            [doc], target, expected_host=expected_host,
            expected_layer=expected_layer, expected_epoch=epoch,
            receipts=receipts)
    except ValueError as exc:
        return [str(exc)]
    return []


def emit_w258_receipt(out_path: Path, doc: dict, *,
                      current_epoch: dict[str, str],
                      expected_host: str, expected_layer: str,
                      force_refresh: bool = False) -> list[str]:
    """Write *doc* to *out_path* after epoch + ingest gates.

    Returns the problem list (``[]`` means written). An existing file
    with a drifted ``pkg_cas_epoch`` is never merged or overwritten
    unless ``force_refresh`` quarantines it first; a same-epoch file
    merges additively (executed cells survive the re-plan).
    """
    if out_path.is_file() and not force_refresh:
        problems = cached_receipt_epoch_problems(out_path, current_epoch)
        if problems:
            return problems
        try:
            existing = json.loads(out_path.read_text(encoding="utf-8"))
        except (OSError, ValueError) as exc:
            return ["unreadable-cached-receipt:%s:%s" % (out_path, exc)]
        if not isinstance(existing, dict) or not isinstance(
                existing.get("cells"), dict):
            return ["bad-cached-receipt:%s:not-a-matrix-doc" % (out_path,)]
        doc = dict(doc)
        doc["cells"] = _merge_w258_cells(existing["cells"], doc["cells"])
        doc["packages"] = sorted({k.split("\0")[0] for k in doc["cells"]})
        counts: dict[str, int] = {}
        for cell in doc["cells"].values():
            status = str(cell.get("status", "PENDING"))
            counts[status] = counts.get(status, 0) + 1
        doc["summary"] = {
            "cells_total": len(doc["cells"]),
            "status_counts": counts,
            "conflicts_resolved": 0,
        }
    problems = verify_w258_receipt(
        doc, expected_host=expected_host, expected_layer=expected_layer
    )
    if problems:
        return problems
    out_path.parent.mkdir(parents=True, exist_ok=True)
    out_path.write_text(
        json.dumps(doc, indent=2, sort_keys=True) + "\n", encoding="utf-8"
    )
    return []


def w258_remote_receipt_path(host: str) -> str:
    """Absolute remote receipt path on *host*'s scratch root."""
    return default_remote_work(normalize_remote_host(host)) + "/" + W258_REMOTE_RECEIPT_NAME


def _w258_remote_nix_prefix(checkout: str) -> list[str]:
    """``nix develop --offline`` prefix running commands in *checkout*.

    The experimental features ride as two separate single-word flags:
    ``remote_ssh.sh`` re-joins argv through the remote shell, so any
    space inside one argv element would be re-split on the far side.
    """
    return ["nix", "--extra-experimental-features", "nix-command",
            "--extra-experimental-features", "flakes",
            "develop", "--offline", checkout, "--command"]


def w258_remote_matrix_argv(host: str, variants: list[str],
                            layer: str, checkout: str,
                            packages: list[str]) -> list[str]:
    """``remote_ssh.sh`` argv running the matrix L0 slice on *host*.

    Pure argv construction; nothing is executed. Runs inside the
    checkout's offline Nix dev shell (absolute script path: the remote
    home directory carries no repo and bare ``python3`` is absent from
    the default PATH) and forwards the explicit package pin names (so
    the executed slice is exactly the planned set), the canonical
    variant list, layer, and remote host so the remote run stamps honest
    same-arch provenance (cf. the matrix remote-host execution gate).
    """
    if not packages:
        raise ValueError("no packages selected for the remote matrix slice")
    canonical_host = normalize_remote_host(host)
    cmd = _w258_remote_nix_prefix(checkout) + [
        "env",
        "RUN_STAMAGE_MATRIX_TOOLCHAIN_GHC=" + LINUX9_NATIVE_GHC_BIN,
        "python3", checkout + "/scripts/run_stackage_matrix.py",
        "--packages", ",".join(packages),
        "--layer", layer,
        "--remote-host", canonical_host,
        "--out", w258_remote_receipt_path(canonical_host)]
    for variant in variants:
        cmd += ["--variant", variant]
    return remote_ssh_argv(canonical_host, *cmd)


def w258_remote_epoch_argv(host: str, checkout: str) -> list[str]:
    """``remote_ssh.sh`` argv hashing the remote checkout's epoch files."""
    canonical_host = normalize_remote_host(host)
    rels: list[str] = []
    for paths in PKG_CAS_EPOCH_COMPONENTS.values():
        rels.extend(paths)
    return remote_ssh_argv(
        canonical_host,
        *(_w258_remote_nix_prefix(checkout)
          + ["sha256sum"] + [checkout + "/" + rel for rel in sorted(set(rels))]),
    )


def parse_remote_epoch_output(text: str) -> dict[str, str]:
    """Parse ``sha256sum`` output into a ``pkg_cas_epoch`` mapping.

    Every pinned epoch component file must be present exactly once;
    anything else (missing files, malformed lines, ``sha256sum``
    diagnostics) raises ``ValueError`` (fail closed: never stamp an
    unverified epoch on a live receipt).
    """
    rel_for_component = {
        rel: component
        for component, paths in PKG_CAS_EPOCH_COMPONENTS.items()
        for rel in paths
    }
    digests: dict[str, str] = {}
    for line in str(text).splitlines():
        parts = line.strip().split()
        if len(parts) != 2:
            raise ValueError("bad sha256sum line %r" % (line,))
        digest, path = parts
        if (len(digest) != 64
                or any(c not in "0123456789abcdef" for c in digest)):
            raise ValueError("bad sha256sum digest %r" % (line,))
        for rel, component in rel_for_component.items():
            if path == rel or path.endswith("/" + rel):
                if component in digests:
                    raise ValueError(
                        "duplicate epoch component %r" % (component,))
                digests[component] = digest[:EPOCH_DIGEST_LEN]
    missing = sorted(set(PKG_CAS_EPOCH_COMPONENTS) - set(digests))
    if missing:
        raise ValueError("remote epoch missing components: %s"
                         % (", ".join(missing),))
    return digests


def fetch_remote_epoch(host: str, checkout: str,
                       timeout_secs: int = 300) -> dict[str, str]:
    """Hash the remote checkout's epoch files (fail closed)."""
    proc = subprocess.run(w258_remote_epoch_argv(host, checkout),
                          timeout=timeout_secs, stdout=subprocess.PIPE,
                          stderr=subprocess.PIPE, text=True)
    if proc.returncode != 0:
        raise ValueError(
            "remote epoch probe failed (rc=%d): %s"
            % (proc.returncode, proc.stderr.strip()[-500:]))
    try:
        return parse_remote_epoch_output(proc.stdout)
    except ValueError as exc:
        raise ValueError("unverifiable remote epoch: %s" % (exc,))


def w258_rsync_receipt_argv(host: str, local_path: Path) -> list[str]:
    """``remote_ssh.sh --rsync`` argv fetching the remote receipt home."""
    canonical_host = normalize_remote_host(host)
    return [
        str(ROOT / "scripts" / "remote_ssh.sh"),
        "--rsync",
        "%s:%s" % (canonical_host, w258_remote_receipt_path(canonical_host)),
        str(local_path),
    ]


def run_w258_linux9_l0(*, remote_host: str | None, linux9: bool,
                       target_variants: list[str], layer_raw: str | None,
                       package_args: list[str],
                       packages_file: Path | None,
                       emit_receipt: Path | None,
                       pkg_cas_dir: Path | None,
                       remote_checkout: str | None,
                       force_refresh: bool, dry_run: bool, execute: bool,
                       timeout_secs: int,
                       ingest_into: Path | None = None,
                       epoch_pin: str | None = None) -> int:
    """Plan (and optionally execute) the Linux L0 live campaign."""
    try:
        host = resolve_w258_host(remote_host, linux9)
        variants = parse_target_variants(target_variants)
        layer = parse_w258_layer(layer_raw)
        pins = load_package_pins(packages_file, package_args)
        if not pins:
            pins = default_l0_package_pins()
        if not pins:
            raise ValueError(
                "no packages selected: pass --package name==version or "
                "--packages-file"
            )
        epoch = compute_pkg_cas_epoch()
        pin = (epoch_pin or "").strip().lower() or None
        if pin is not None and (len(pin) != 64 or any(
                c not in "0123456789abcdef" for c in pin)):
            raise ValueError(
                "bad --epoch %r, want a 64-hex sha256 of the pkg-cas "
                "epoch fingerprint" % (epoch_pin,))
        current_sha = hashlib.sha256(
            epoch_fingerprint(epoch).encode("utf-8")).hexdigest()
        if pin is not None and pin != current_sha:
            raise ValueError(
                "stale-pkg-cas-epoch: current epoch sha256 %s != "
                "pinned --epoch %s; refusing to plan or ingest"
                % (current_sha, pin))
        checkout = (remote_checkout or "").strip() or W258_REMOTE_CHECKOUT
    except ValueError as exc:
        print("error: %s" % (exc,), file=sys.stderr)
        return 2
    try:
        matrix = _load_matrix_driver()
    except ValueError as exc:
        print("error: %s" % (exc,), file=sys.stderr)
        return 2
    arch = matrix.host_os_arch(host)
    print("remote: host=%s arch=%s work=%s store=%s" % (
        host, arch, default_remote_work(host),
        remote_nix_store_root(host)))
    print("campaign: layer=%s variants=%s packages=%d epoch=%s" % (
        layer, ",".join(variants), len(pins), epoch_fingerprint(epoch)))
    if pkg_cas_dir is not None:
        _, stale = find_stale_cached_receipts(pkg_cas_dir, epoch)
        if stale:
            print("pkg-cas: %d stale cached receipt(s) under %s:" % (
                len(stale), pkg_cas_dir))
            for path in stale:
                print("stale-pkg-cas-epoch:" + str(path))
            if not force_refresh:
                print("error: refusing to serve stale cached package "
                      "receipts; re-run with --force-refresh to quarantine "
                      "them", file=sys.stderr)
                return 2
            for path in quarantine_stale_receipts(stale, epoch):
                print("quarantined:" + str(path))
    try:
        doc = build_w258_receipt(packages=pins, variants=variants,
                                 host=host, layer=layer, epoch=epoch)
    except ValueError as exc:
        print("error: %s" % (exc,), file=sys.stderr)
        return 2
    if emit_receipt is not None and not execute:
        problems = emit_w258_receipt(
            emit_receipt, doc, current_epoch=epoch,
            expected_host=host, expected_layer=layer,
            force_refresh=force_refresh,
        )
        for problem in problems:
            print(problem, file=sys.stderr)
        if problems:
            return 2
        print("receipt: wrote %s (%d cells)" % (
            emit_receipt, doc["summary"]["cells_total"]))
    if ingest_into is not None and not execute:
        source_doc = doc
        if emit_receipt is not None and emit_receipt.is_file():
            try:
                source_doc = json.loads(
                    emit_receipt.read_text(encoding="utf-8"))
            except (OSError, ValueError) as exc:
                print("error: emitted receipt unreadable for ingest: %s"
                      % (exc,), file=sys.stderr)
                return 2
        problems = ingest_w258_into_summary(
            source_doc, ingest_into, epoch=epoch,
            expected_host=host, expected_layer=layer,
            receipts=[str(emit_receipt)] if emit_receipt is not None
            else ["run_stackage_conformance linux9-l0 (planned)"])
        for problem in problems:
            print(problem, file=sys.stderr)
        if problems:
            return 2
        print("ingested %d cells -> %s" % (
            len(source_doc.get("cells", {})), ingest_into))
    names = sorted({name for name, _ in pins})
    try:
        matrix_argv = w258_remote_matrix_argv(
            host, variants, layer, checkout, names)
    except ValueError as exc:
        print("error: %s" % (exc,), file=sys.stderr)
        return 2
    print("remote-matrix: " + " ".join(matrix_argv))
    if not execute:
        print("dry-run: planned only; pass --execute to run on %s" % (host,))
        return 0
    try:
        remote_epoch = fetch_remote_epoch(host, checkout)
    except ValueError as exc:
        print("error: %s" % (exc,), file=sys.stderr)
        return 2
    print("remote-epoch: %s (checkout %s)"
          % (epoch_fingerprint(remote_epoch), checkout))
    proc = subprocess.run(matrix_argv, timeout=timeout_secs)
    if proc.returncode != 0:
        print("error: remote matrix run failed (rc=%d)" % proc.returncode,
              file=sys.stderr)
        return proc.returncode
    fetched = (emit_receipt.parent / (emit_receipt.stem + ".remote.json")
               if emit_receipt is not None else Path("w258-l0-remote.json"))
    fetched.parent.mkdir(parents=True, exist_ok=True)
    proc = subprocess.run(w258_rsync_receipt_argv(host, fetched),
                          timeout=min(timeout_secs, 600))
    if proc.returncode != 0:
        print("error: receipt fetch failed (rc=%d)" % proc.returncode,
              file=sys.stderr)
        return proc.returncode
    try:
        remote_doc = json.loads(fetched.read_text(encoding="utf-8"))
    except (OSError, ValueError) as exc:
        print("error: fetched receipt unreadable: %s" % (exc,),
              file=sys.stderr)
        return 2
    problems = verify_w258_receipt(
        remote_doc, expected_host=host, expected_layer=layer
    )
    for problem in problems:
        print(problem, file=sys.stderr)
    if problems:
        return 2
    remote_doc["pkg_cas_epoch"] = dict(remote_epoch)
    remote_doc["pkg_cas_epoch_fingerprint"] = epoch_fingerprint(remote_epoch)
    remote_doc["epoch_sha256"] = hashlib.sha256(
        epoch_fingerprint(remote_epoch).encode("utf-8")).hexdigest()
    if emit_receipt is not None:
        problems = emit_w258_receipt(
            emit_receipt, remote_doc, current_epoch=remote_epoch,
            expected_host=host, expected_layer=layer,
            force_refresh=True,
        )
        for problem in problems:
            print(problem, file=sys.stderr)
        if problems:
            return 2
        print("receipt: wrote %s (%d cells)" % (
            emit_receipt, len(remote_doc.get("cells", {}))))
    if ingest_into is not None:
        problems = ingest_w258_into_summary(
            remote_doc, ingest_into, epoch=remote_epoch,
            expected_host=host, expected_layer=layer,
            receipts=[str(emit_receipt)] if emit_receipt is not None
            else ["run_stackage_conformance linux9-l0 (remote receipt)"])
        for problem in problems:
            print(problem, file=sys.stderr)
        if problems:
            return 2
        print("ingested %d cells -> %s" % (
            len(remote_doc.get("cells", {})), ingest_into))
    return 0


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

    e = sub.add_parser("epoch", help="print the .pkg-cas epoch fingerprint")
    e.add_argument("--root", type=Path, default=ROOT,
                   help="repository root the epoch is computed from")

    w = sub.add_parser("linux9-l0",
                       help="plan/execute the Linux L0 live campaign "
                       "on x86_64-linux-9")
    w.add_argument("--linux9", action="store_true",
                   help="select the canonical x86_64-linux-9 builder "
                   "(fail closed with a non-Linux --remote-host)")
    w.add_argument("--remote-host", default=W258_LINUX_HOST,
                   help="campaign host (default: %s)" % W258_LINUX_HOST)
    w.add_argument("--target-variant", action="append", default=[],
                   help="repeatable, comma-splittable variant key; default "
                   "is the canonical VARIANT_ORDER subset "
                   "(temurin-jar, graal-jar, ghc-ng-ncg, stock)")
    w.add_argument("--layer", default=W258_LAYER_DEFAULT,
                   help="campaign layer L0..L3 (default: L0)")
    w.add_argument("--package", action="append", default=[],
                   help="package pin as name==version (repeatable)")
    w.add_argument("--packages-file", type=Path, default=None,
                   help="JSON list of {name, version} package pins")
    w.add_argument("--emit-receipt", type=Path, default=None,
                   help="matrix-schema receipt path consumable by "
                   "ingest_stackage_results.py")
    w.add_argument("--ingest-into", type=Path, default=None,
                   help="also ingest this run's verified receipt into "
                   "the Stackage summary at this path (schema of "
                   "docs/reports/stackage-matrix-runs.json) after the "
                   "exact INV-COMP-008 epoch + ingest gates; the "
                   "summary is untouched when verification refuses")
    w.add_argument("--epoch", default=None,
                   help="pinned 64-hex sha256 of the expected .pkg-cas "
                   "epoch fingerprint (INV-COMP-008); a drifted pin "
                   "refuses before any receipt is emitted or ingested")
    w.add_argument("--pkg-cas-dir", type=Path, default=None,
                   help="cached package receipts gated by the epoch "
                   "(stale entries refused, never served)")
    w.add_argument("--remote-checkout", default=W258_REMOTE_CHECKOUT,
                   help="repo checkout on the builder the remote slice "
                   "runs from (default: %s)" % W258_REMOTE_CHECKOUT)
    w.add_argument("--force-refresh", action="store_true",
                   help="quarantine stale cached receipts and re-emit fresh "
                   "instead of refusing")
    w.add_argument("--dry-run", action="store_true",
                   help="plan only: validate, emit the planned receipt, "
                   "and print the remote commands (default)")
    w.add_argument("--execute", action="store_true",
                   help="run the remote matrix slice via remote_ssh.sh "
                   "and fetch the verified receipt home")
    w.add_argument("--timeout", type=int, default=14400)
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
    if args.command == "epoch":
        epoch = compute_pkg_cas_epoch(args.root)
        print(json.dumps(epoch, indent=2, sort_keys=True))
        print("fingerprint: " + epoch_fingerprint(epoch))
        return 0
    if args.command == "linux9-l0":
        return run_w258_linux9_l0(
            remote_host=args.remote_host, linux9=args.linux9,
            target_variants=args.target_variant, layer_raw=args.layer,
            package_args=args.package, packages_file=args.packages_file,
            emit_receipt=args.emit_receipt, pkg_cas_dir=args.pkg_cas_dir,
            remote_checkout=args.remote_checkout,
            force_refresh=args.force_refresh, dry_run=args.dry_run,
            execute=args.execute, timeout_secs=args.timeout,
            ingest_into=args.ingest_into, epoch_pin=args.epoch)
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
