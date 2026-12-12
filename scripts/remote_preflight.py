#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Fast 3-layer pre-run preflight + INV-COMP-008 cache/daemon epoch invalidation.

Layer 1 (local static command lint, < 50ms): ``lint_remote_command`` runs
``bash -n`` over an enqueue-time shell command and refuses the exact command
shapes that burned remote builders on 2026-12-07 (missing ``PREFIX=``,
``install-demo`` as a pixel/testsuite command without a native installer,
unvalidated ``demo-boot-seed`` snapshots, raw-src ``GHC_SRC``, ``unset
PYTHONPATH`` inside ``nix develop``, bare ``ssh``/``scp``, bad bundle refs).
See Note [Preflight layer 1].

Layer 2 (cached remote capability probe, < 1.5s): ``probe_host_capabilities``
issues ONE bounded SSH probe per host (10s timeout, cached 600s) returning the
disk/repo/snapshot/toolchain/lock facts a job needs; ``host_satisfies_job``
derives the required capabilities from the job label/command; and
``clear_stale_index_lock`` removes a stale ``.git/index.lock`` only when no
live ``git`` process runs on that host (job-1460). Every live-SSH seam is an
injectable ``ssh_fn`` so unit tests stay 100% hermetic.
See Note [Preflight layer 2].

Layer 3 (diff-scoped pre-land gate + epoch invalidation):
``select_preland_checks`` maps touched paths to fast bounded checks, and
``needs_epoch_invalidation`` reports whether any touched path can change
compiler/RTS/CAS/ghcd artifacts (``INV-COMP-008``). Consumers:
``scripts/fleet_harvest.py`` (``--preland-gate`` + golden-build epoch stamp)
and ``scripts/pixel_remote_bootstrap.sh`` (``GHC_JVM_EPOCH_SHA`` + stale
``ghcd`` stop). See Note [Preflight layer 3].

Stdlib only. Every subprocess call carries an explicit timeout.
"""

from __future__ import annotations

import argparse
import json
import os
import re
import shlex
import subprocess
import sys
import time
from pathlib import Path

REPO = Path(__file__).resolve().parents[1]

# Note [Preflight layer 1]: each rule below names the real builder failure it
# encodes (job ids from 2026-12-07). The lint must stay under 50ms: only one
# ``bash -n`` subprocess plus linear regex scans, no network, no disk walks.

# Note [Preflight layer 2]: one SSH round trip carries a single shell probe
# emitting ``KEY=value`` lines; parsing happens locally. Results are cached
# per host for 600s under HOST_CAPS_CACHE so a burst of enqueues costs one
# probe. The default ssh_fn shells out to scripts/remote_ssh.sh with a hard
# 10s remote timeout; callers (and all unit tests) may inject any
# ``ssh_fn(host, remote_cmd, timeout_s) -> str`` instead.

# Note [Preflight layer 3]: the pre-land gate runs only fast bounded checks
# (py_compile / bash -n / the two fast compiler make targets plus the fast
# CompilerAbiCheck legs). Anything heavier stays in its own check target.
# Epoch invalidation (INV-COMP-008) is deliberately broad: any touched file
# under the compiler/RTS/CAS/ghcd/driver/bootstrap paths invalidates the
# golden-build snapshot and the ghcd/.pkg-cas epoch, because a missed edge
# silently serves stale bytecode while a spurious invalidation only costs a
# rebuild.

HOST_CAPS_CACHE = "/tmp/jvm-ghc-events/host-caps-cache.json"
HOST_CAPS_TTL_S = 600
HOST_PROBE_TIMEOUT_S = 10

REMOTE_REPO_CANDIDATES = (
    "/private/tmp/jvm-ghc-d3-clean",
    "/private/tmp/jvm-ghc-d4-clean",
    "/private/tmp/jvm-ghc-d5-clean",
    "/tmp/jvm-ghc-d3-clean",
    "/tmp/jvm-ghc-d4-clean",
    "/tmp/jvm-ghc-d5-clean",
    "/build/jvm-ghc-linux9-clean",
)

BOOT_SNAP_CANDIDATES = (
    "/private/tmp/d3-boot-snap",
    "/private/tmp/d4-boot-snap",
    "/private/tmp/d5-boot-snap",
    "/build/linux9-boot-snap",
)

# Paths whose modification can change compiler/RTS/CAS/ghcd artifacts, hence
# require INV-COMP-008 epoch invalidation (golden-build + ghcd + .pkg-cas).
_EPOCH_PREFIXES = (
    "jvm/compiler",
    "jvm/rts",
    "jvm/validator",
    "native-hs/ghcd",
    "native-hs/cas",
    "native-hs/pkg-cas",
    # Live unified-compiler roots (Goal 0037): the hs-source-dirs of
    # the locked `exe:ghc` (native-hs/ghcd/ghcd.cabal) and mstg-omni
    # (native-hs/mstg/mstg-omni.cabal). Must stay in sync with
    # compute_boot_epoch in scripts/pixel_remote_bootstrap.sh.
    "native-hs/mstg",
    "native-hs/jstg",
    "native-hs/codegen",
    "native-hs/clr",
    "native-hs/llvm",
    "native-hs/wasmgc",
    "native-hs/declscc",
    "native-hs/driver",
    "driver",
)
_EPOCH_FILES = frozenset({
    "scripts/pixel_remote_bootstrap.sh",
})

# Cap the number of files spliced into a single py_compile / bash -n command
# so an enormous diff cannot build a pathological argv.
MAX_SPLICED_FILES = 200


def lint_remote_command(cmd: str, label: str = "") -> list[str]:
    """Lint an enqueue-time shell command; return violation strings (empty OK).

    Runs ``bash -n`` first (shell syntax), then the job-anchored refusal
    rules. Pure local work, no network; well under the 50ms budget.
    """
    violations: list[str] = []
    text = cmd or ""
    try:
        proc = subprocess.run(
            ["bash", "-n"], input=text, capture_output=True, text=True,
            timeout=10)
    except (OSError, subprocess.SubprocessError) as exc:
        violations.append("cannot run bash -n preflight: " + str(exc))
        return violations
    if proc.returncode != 0:
        first = (proc.stderr or "").strip().splitlines()
        detail = first[0] if first else "parse failed"
        violations.append("shell syntax error (bash -n): " + detail)
    # install-demo without PREFIX= (job-1513/1514).
    if "install-demo" in text and "PREFIX=" not in text:
        violations.append(
            "refusing 'install-demo' without 'PREFIX=' "
            "(job-1513/1514: install prefix must be explicit)")
    # install-demo as a pixel/testsuite command without a native installer
    # (job-1525/1526: compiler must be a native executable).
    combined = (label or "") + "\n" + text
    if ("install-demo" in text
            and any(m in combined for m in ("pixel", "testsuite", "runtests"))
            and "install-native-cli" not in text
            and "install-native-command" not in text):
        violations.append(
            "refusing pixel/testsuite 'install-demo' without "
            "'install-native-cli'/'install-native-command' "
            "(job-1525/1526: compiler must be a native executable)")
    # Unvalidated demo-boot-seed snapshot (job-1510..1512: missing
    # validation-receipt.json).
    if re.search(r"--snapshot-from\s+\S*demo-boot-seed", text):
        violations.append(
            "refusing --snapshot-from .../demo-boot-seed "
            "(job-1510..1512: seed lacks validation-receipt.json; "
            "use a validated boot snapshot)")
    # Direct raw-src GHC tree (job-1432/1433).
    if re.search(r"GHC_SRC\s*=\s*\S*raw-src", text):
        violations.append(
            "refusing direct GHC_SRC=...raw-src "
            "(job-1432/1433: use the extracted GHC source tree)")
    # unset PYTHONPATH inside nix develop (job-1501: jsonschema
    # PackageNotFoundError from a skewed inline environment).
    if "unset PYTHONPATH" in text and "nix develop" in text:
        violations.append(
            "refusing 'unset PYTHONPATH' inside 'nix develop --command ...' "
            "(job-1501: jsonschema PackageNotFoundError; sanitize the "
            "environment before entering nix develop)")
    # Bare ssh/scp without BatchMode=yes or the wrapper (hang risk).
    if (re.search(r"(^|[\s;&|])ssh\s", text)
            and "BatchMode=yes" not in text
            and "remote_ssh" not in text):
        violations.append(
            "refusing bare 'ssh' without 'BatchMode=yes' or "
            "scripts/remote_ssh.sh (interactive-auth hang risk)")
    if (re.search(r"(^|[\s;&|])scp\s", text)
            and "BatchMode=yes" not in text
            and "remote_ssh" not in text):
        violations.append(
            "refusing bare 'scp' without 'BatchMode=yes' or "
            "scripts/remote_ssh.sh (interactive-auth hang risk)")
    # Broad-name process signalling (pkill by cmdline pattern) can hit
    # unrelated processes on a shared remote Mac and cannot prove the
    # pid still belongs to the intended daemon (recycled pid). Owned
    # daemons stop via their socket/Popen owner, never by name pattern.
    if re.search(r"(^|[\s;&|])pkill(\s|$)", text):
        violations.append(
            "refusing 'pkill' in a remote command (broad cmdline-pattern "
            "signalling can hit unrelated/recycled-pid processes; stop "
            "owned daemons via their socket owner, e.g. --daemon-stop)")
    # Bad bundle ref (unqualified master does not resolve on fetch).
    if ("git bundle create" in text
            and re.search(r"(?<![\w/])master(?![\w/])", text)
            and "refs/heads/master" not in text):
        violations.append(
            "refusing 'git bundle create ... master' without "
            "'refs/heads/master' (unqualified ref is a bad bundle ref)")
    return violations


def _probe_script() -> str:
    """Single remote shell probe emitting KEY=value lines (one SSH call).

    Checks both active PATH and ``/nix/store/*`` under POSIX ``sh`` so bare
    non-interactive SSH (without ``nix develop`` on PATH, and under zsh login
    shells where unmatched globs error) still detects provisioned Nix store
    toolchains accurately.
    """
    repos = " ".join(REMOTE_REPO_CANDIDATES)
    snaps = " ".join(BOOT_SNAP_CANDIDATES)
    inner = (
        "R=''; for d in " + repos + "; do"
        " if [ -d \"$d\" ]; then R=\"$d\"; break; fi; done;"
        " echo \"repo_dir=${R}\";"
        " S=''; for s in " + snaps + "; do"
        " if [ -f \"$s/validation-receipt.json\" ];"
        " then S=\"$s\"; break; fi; done;"
        " echo \"boot_snap=${S}\";"
        # Note [x86_64-linux-9 builder wiring]: the Linux builder's scratch
        # lives on the 1.9 TiB XFS NVMe volume at ``/build`` (``/tmp`` is a
        # small tmpfs there), so probe ``/build`` first and fall back to
        # ``/private/tmp`` for the Darwin Macs. Braces group the fallback
        # so ``awk`` reads exactly one ``df`` output either way.
        " { df -k /build 2>/dev/null"
        " || df -k /private/tmp 2>/dev/null; }"
        " | awk 'NR==2{print \"disk_kb=\"$4}';"
        " { ghc-pkg --version 2>/dev/null | grep -q '9\\.14'"
        " || ls -d /nix/store/*-ghc-9.14*/bin/ghc-pkg >/dev/null 2>&1; }"
        " && echo has_ghc_914=1 || echo has_ghc_914=0;"
        " { command -v ghc-jvm-frontend >/dev/null 2>&1"
        " || ls -d /nix/store/*-ghc-jvm-frontend-0.1 >/dev/null 2>&1; }"
        " && echo has_frontend=1 || echo has_frontend=0;"
        " { ghc --version 2>/dev/null | grep -q '9\\.14'"
        " || ls -d /nix/store/*-ghc-jvm-native-oracle-9.14/bin/ghc"
        " >/dev/null 2>&1; }"
        " && echo has_native_oracle=1 || echo has_native_oracle=0;"
        " { java -version 2>&1 | grep -qi 'temurin'"
        " || ls -d /nix/store/*-temurin-bin-25* >/dev/null 2>&1; }"
        " && echo has_temurin=1 || echo has_temurin=0;"
        " { java -version 2>&1 | grep -qi 'graal'"
        " || ls -d /nix/store/*-graalvm* >/dev/null 2>&1; }"
        " && echo has_graal=1 || echo has_graal=0;"
        " if [ -n \"$R\" ] && [ -e \"$R/.git/index.lock\" ];"
        " then echo stale_index_lock=1; else echo stale_index_lock=0; fi;"
        # ``os_arch`` is ``<uname -m>-<lowercased uname -s>``, e.g.
        # ``x86_64-linux`` on the Linux builder or ``arm64-darwin`` on the
        # Macs; ``host_satisfies_job`` uses it for OS-family routing.
        " echo \"os_arch=$(uname -m)-$(uname -s | tr A-Z a-z)\";"
    )
    return "sh -c " + shlex.quote(inner)


def _default_ssh_fn(host: str, remote_cmd: str,
                    timeout_s: float = HOST_PROBE_TIMEOUT_S) -> str:
    """Run one remote command via scripts/remote_ssh.sh; return stdout."""
    script = REPO / "scripts" / "remote_ssh.sh"
    proc = subprocess.run(
        [str(script), host, remote_cmd],
        capture_output=True, text=True, timeout=timeout_s + 10)
    if proc.returncode != 0:
        raise RuntimeError("remote probe failed on " + host + ": "
                           + (proc.stderr or "").strip()[:200])
    return proc.stdout or ""


def _unreachable_caps() -> dict:
    """Fail-closed capability dict for an unreachable/unprobed host."""
    return {
        "reachable": False,
        "disk_avail_gb": None,
        "repo_dir": None,
        "boot_snap": None,
        "os_arch": None,
        "has_ghc_914": False,
        "has_frontend": False,
        "has_native_oracle": False,
        "has_temurin": False,
        "has_graal": False,
        "stale_index_lock": False,
    }


def _parse_probe_output(out: str) -> dict:
    """Parse KEY=value probe lines into the capability dict (never raises)."""
    vals: dict[str, str] = {}
    try:
        for line in (out or "").splitlines():
            line = line.strip()
            if not line or "=" not in line:
                continue
            key, _, value = line.partition("=")
            key = key.strip()
            if re.fullmatch(r"[A-Za-z_][A-Za-z0-9_]*", key or ""):
                vals[key] = value.strip()
    except Exception:
        return _unreachable_caps()
    try:
        disk_kb = float(vals.get("disk_kb", ""))
        disk_gb: float | None = disk_kb / 1048576.0
    except (TypeError, ValueError):
        disk_gb = None
    repo = vals.get("repo_dir") or None
    snap = vals.get("boot_snap") or None
    return {
        "reachable": True,
        "disk_avail_gb": disk_gb,
        "repo_dir": repo,
        "boot_snap": snap,
        "os_arch": vals.get("os_arch") or None,
        "has_ghc_914": vals.get("has_ghc_914") == "1",
        "has_frontend": vals.get("has_frontend") == "1",
        "has_native_oracle": vals.get("has_native_oracle") == "1",
        "has_temurin": vals.get("has_temurin") == "1",
        "has_graal": vals.get("has_graal") == "1",
        "stale_index_lock": vals.get("stale_index_lock") == "1",
    }


def _read_caps_cache(path: str) -> dict:
    try:
        with open(path, encoding="utf-8") as fh:
            data = json.load(fh)
        return data if isinstance(data, dict) else {}
    except (OSError, ValueError):
        return {}


def probe_host_capabilities(host: str, ssh_fn=None,
                            cache_path: str | None = None,
                            cache_ttl_s: float = HOST_CAPS_TTL_S,
                            timeout_s: float = HOST_PROBE_TIMEOUT_S) -> dict:
    """Probe one host's capabilities (cached 600s); fail closed when down.

    ``ssh_fn(host, remote_cmd, timeout_s) -> str`` injects the transport
    (default: scripts/remote_ssh.sh). Returns the capability dict; when the
    host is unreachable every ``has_*`` is False and ``reachable`` is False.
    """
    if not host or not str(host).strip():
        return _unreachable_caps()
    cache_file = HOST_CAPS_CACHE if cache_path is None else cache_path
    now = time.time()
    if cache_file:
        try:
            entry = _read_caps_cache(str(cache_file)).get(str(host))
            if (isinstance(entry, dict)
                    and isinstance(entry.get("caps"), dict)
                    and now - float(entry.get("at", 0)) < float(cache_ttl_s)):
                return dict(entry["caps"])
        except (TypeError, ValueError):
            pass
    run = ssh_fn or _default_ssh_fn
    try:
        out = run(str(host), _probe_script(), timeout_s)
    except Exception:
        return _unreachable_caps()
    caps = _parse_probe_output(out)
    if cache_file:
        try:
            os.makedirs(os.path.dirname(str(cache_file)), exist_ok=True)
            data = _read_caps_cache(str(cache_file))
            data[str(host)] = {"at": now, "caps": caps}
            tmp = str(cache_file) + ".tmp"
            with open(tmp, "w", encoding="utf-8") as fh:
                json.dump(data, fh, sort_keys=True)
            os.replace(tmp, str(cache_file))
        except OSError:
            pass
    return caps


# Note [x86_64-linux-9 OS-family routing]: the probe reports ``os_arch``
# as ``<uname -m>-<lowercased uname -s>`` (``x86_64-linux`` on the Linux
# builder, ``arm64-darwin`` on the Macs). When both the host family and
# the job family are known, a cross-family placement refuses with a clear
# ``os_arch_mismatch`` tag instead of failing obscurely mid-build. Only
# the job *label* and the explicit *host affinity* declare the job family:
# command text routinely names other fleet hosts (sync/fan-out commands
# via ``scripts/remote_ssh.sh``), so it must not count as a family claim.
# JVM / Hadrian / multibackend jobs carry no extra toolchain requirements
# beyond the pixel/native rules below, so with healthy caps they pass on
# either family -- the affinity/pool layer picks the concrete host.
_LINUX_JOB_MARKERS = ("linux", "x86_64-linux", "nixos", "linux-pool",
                      "any-linux", "x86_64-linux-9")
_DARWIN_JOB_MARKERS = ("darwin", "aarch64-darwin", "macos", "mac-pool",
                       "any-mac")


def _is_native_oracle_bootstrap_job(job: dict) -> bool:
    """True when the job builds/bootstraps the native oracle itself."""
    cmd = str(job.get("cmd", "")).lower()
    return (".#native-ghc" in cmd) or ("bootstrap-native-oracle" in cmd)


_PIXEL_UNITTEST_NAME_RE = re.compile(r"\btest_pixel_[a-z0-9_]*\b")


def host_satisfies_job(caps: dict, job: dict | None) -> tuple[bool, list[str]]:
    """Check probed capabilities against a job's inferred requirements.

    ``pixel`` jobs require the pinned GHC 9.14, the frontend, and a validated
    boot snapshot (plus Graal when ``graal`` appears); jobs mentioning
    ``native`` require the native oracle unless the job itself bootstraps
    ``.#native-ghc`` (e.g. ``job-1705`` on ``x86_64-linux-9``); ``temurin``
    jobs require Temurin. Python unittest module names ``test_pixel_*`` in
    ``cmd`` do not make a build/unittest job a full GHC-testsuite pixel sweep.
    A job naming an OS family (label or host affinity)
    refuses a host of the other family (See Note [x86_64-linux-9 OS-family
    routing]). Returns ``(ok, missing)`` where ``missing`` names the unmet keys.
    """
    if not isinstance(caps, dict) or not caps.get("reachable"):
        return False, ["unreachable"]
    if not isinstance(job, dict):
        return False, ["invalid job"]
    text = (str(job.get("label", "")) + "\n"
            + str(job.get("cmd", ""))).lower()
    pixel_text = _PIXEL_UNITTEST_NAME_RE.sub("", text)
    missing: list[str] = []
    if "pixel" in pixel_text:
        if not caps.get("has_ghc_914"):
            missing.append("has_ghc_914")
        if not caps.get("has_frontend"):
            missing.append("has_frontend")
        if not caps.get("boot_snap"):
            missing.append("boot_snap")
        if "graal" in text and not caps.get("has_graal"):
            missing.append("has_graal")
        if "temurin" in text and not caps.get("has_temurin"):
            missing.append("has_temurin")
    if ("native" in text and not _is_native_oracle_bootstrap_job(job)
            and not caps.get("has_native_oracle")):
        missing.append("has_native_oracle")
    os_arch = str(caps.get("os_arch") or "").lower()
    if os_arch:
        try:
            family_text = (str(job.get("label", "")) + "\n"
                           + str(job.get("host_affinity", ""))).lower()
        except Exception:
            family_text = ""
        wants_linux = any(m in family_text for m in _LINUX_JOB_MARKERS)
        wants_darwin = any(m in family_text for m in _DARWIN_JOB_MARKERS)
        is_linux_host = "linux" in os_arch
        is_darwin_host = ("darwin" in os_arch or "mac" in os_arch)
        if wants_linux and not wants_darwin \
                and is_darwin_host and not is_linux_host:
            missing.append("os_arch_mismatch: linux job on " + os_arch)
        elif wants_darwin and not wants_linux \
                and is_linux_host and not is_darwin_host:
            missing.append("os_arch_mismatch: darwin job on " + os_arch)
    return (len(missing) == 0), missing


def clear_stale_index_lock(host: str, repo_dir: str | None, ssh_fn=None,
                           timeout_s: float = HOST_PROBE_TIMEOUT_S) -> bool:
    """Remove ``<repo_dir>/.git/index.lock`` iff no live git runs on *host*.

    Returns True when it is safe to proceed (no lock present, or a stale lock
    was removed); False when a live ``git`` process holds the lock (left in
    place) or the probe failed. Never raises.
    """
    if not host or not repo_dir:
        return True
    run = ssh_fn or _default_ssh_fn
    lock = repo_dir.rstrip("/") + "/.git/index.lock"
    try:
        present = run(host,
                      "test -e " + shlex.quote(lock)
                      + " && echo present || echo absent",
                      timeout_s).strip()
    except Exception:
        return False
    if "present" not in present:
        return True
    # Job-1460 guard: only unlink when no live git process could own it.
    try:
        git_state = run(host,
                        "pgrep -x git >/dev/null 2>&1"
                        " && echo GIT_LIVE=yes || echo GIT_LIVE=no",
                        timeout_s)
    except Exception:
        return False
    if "GIT_LIVE=yes" in git_state:
        return False
    try:
        run(host, "rm -f " + shlex.quote(lock), timeout_s)
        verify = run(host,
                     "test -e " + shlex.quote(lock)
                     + " && echo present || echo absent",
                     timeout_s).strip()
    except Exception:
        return False
    return "present" not in verify


def _normalized_paths(changed_files) -> list[str]:
    out: list[str] = []
    for entry in changed_files or []:
        text = str(entry).strip().lstrip("./")
        if text:
            out.append(text)
    return out


def select_preland_checks(changed_files) -> list[str]:
    """Map touched paths to fast bounded pre-land checks (shell strings)."""
    files = _normalized_paths(changed_files)
    checks: list[str] = []
    if any(f == "jvm/compiler" or f.startswith("jvm/compiler/")
           for f in files):
        checks.append("make compiler-build-fast")
        checks.append("make compiler-test-build-fast")
        # Fast CompilerAbiCheck legs (shardDerivedBound /
        # Wave5OptimizedClosureCheck); same invocation shape as
        # tests/foundation/test_pixel_w166_compiler_abi_triad.py, run after
        # the two fast builds materialize the classes.
        checks.append(
            "java -Xmx1g -cp "
            ".build/jvm/rts:.build/jvm/compiler:.build/jvm/compiler-test "
            "ghcjvm.compiler.CompilerAbiCheck")
    py_files = sorted({f for f in files
                       if f.startswith("scripts/") and f.endswith(".py")})
    if py_files:
        checks.append("python3 -m py_compile "
                      + " ".join(shlex.quote(f)
                                 for f in py_files[:MAX_SPLICED_FILES]))
    sh_files = sorted({f for f in files
                       if f.startswith("scripts/") and f.endswith(".sh")})
    if sh_files:
        checks.append("bash -n "
                      + " ".join(shlex.quote(f)
                                 for f in sh_files[:MAX_SPLICED_FILES]))
    return checks


def needs_epoch_invalidation(changed_files) -> bool:
    """True when any touched path can change compiler/RTS/CAS/ghcd artifacts.

    Covers ``INV-COMP-008``: touching the compiler, RTS, ghcd, CAS/pkg-cas,
    driver, or the remote bootstrap invalidates the golden-build snapshot and
    the ghcd/.pkg-cas epoch so workers never reuse stale bytecode.
    """
    for entry in _normalized_paths(changed_files):
        if entry in _EPOCH_FILES:
            return True
        for prefix in _EPOCH_PREFIXES:
            if entry == prefix or entry.startswith(prefix + "/"):
                return True
    return False


def _cmd_lint(args: argparse.Namespace) -> int:
    violations = lint_remote_command(args.lint_cmd, args.label or "")
    if args.json:
        print(json.dumps({"cmd": args.lint_cmd, "label": args.label or "",
                          "violations": violations,
                          "ok": not violations}, sort_keys=True))
    else:
        if violations:
            for violation in violations:
                print("preflight violation: " + violation)
        else:
            print("preflight: clean")
    return 2 if violations else 0


def _cmd_probe(args: argparse.Namespace) -> int:
    caps = probe_host_capabilities(args.probe_host)
    if args.json:
        print(json.dumps({"host": args.probe_host, "caps": caps},
                         sort_keys=True, default=str))
    else:
        for key in ("reachable", "disk_avail_gb", "repo_dir", "boot_snap",
                    "os_arch", "has_ghc_914", "has_frontend",
                    "has_native_oracle", "has_temurin", "has_graal",
                    "stale_index_lock"):
            print(key + ": " + str(caps.get(key)))
    return 0 if caps.get("reachable") else 1


def _cmd_preland(args: argparse.Namespace) -> int:
    files = [f for f in (args.preland_files or "").split(",") if f.strip()]
    checks = select_preland_checks(files)
    epoch = needs_epoch_invalidation(files)
    if args.json:
        print(json.dumps({"files": files, "checks": checks,
                          "epoch_invalidation": epoch}, sort_keys=True))
    else:
        for check in checks:
            print("pre-land check: " + check)
        print("epoch invalidation: " + ("yes" if epoch else "no"))
    return 0


def build_parser() -> argparse.ArgumentParser:
    """CLI: --lint-cmd / --probe-host / --preland-files, with --json."""
    parser = argparse.ArgumentParser(
        description="Fast 3-layer pre-run preflight (stdlib only).")
    parser.add_argument("--label", default="",
                        help="job label for --lint-cmd context")
    parser.add_argument("--lint-cmd", default=None,
                        help="shell command to lint (Layer 1)")
    parser.add_argument("--probe-host", default=None,
                        help="host to capability-probe (Layer 2)")
    parser.add_argument("--preland-files", default=None,
                        help="comma-separated touched paths (Layer 3)")
    parser.add_argument("--json", action="store_true",
                        help="machine-readable JSON output")
    return parser


def main(argv: list[str] | None = None) -> int:
    """Dispatch one CLI layer per invocation (never raises on bad input)."""
    args = build_parser().parse_args(argv)
    if args.lint_cmd is not None:
        return _cmd_lint(args)
    if args.probe_host is not None:
        return _cmd_probe(args)
    if args.preland_files is not None:
        return _cmd_preland(args)
    build_parser().print_usage(sys.stderr)
    return 2


if __name__ == "__main__":
    raise SystemExit(main())
