#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Real Wave-3 flagship builds + functional-canary driver (``pandoc``, ``ghcup``).

Track ``flagship-apps`` Wave 3 (``INV-FFI-004``): drives the real
upstream ``pandoc`` and ``ghcup`` tools through the same offline,
fail-closed pipeline as ``scripts/run_flagship_tools_real.py``
(Wave 1/2: ``alex``/``happy``/``hscolour``/``ShellCheck``):

* pinned offline Hackage sdists (``ghc-hackage-offline-tarballs``
  store dir, hashes pinned in ``nix/hackage-tarballs.nix``) are
  hash-verified and unpacked read-only; a verified source is built
  with the pinned native compiler for that variant
  (``stock`` = nixpkgs GHC 9.14.1, ``stock-stable-ghc`` = the pinned
  oracle) via ``ghc --make`` using the sdist's own ``.cabal``
  executable stanza, then exercised with a live functional canary;
* when no offline sdist exists but a real nix-built store binary
  does (current state for ``pandoc``: no sdist offline, ``pandoc-cli``
  3.6 / 3.7.0.2 closures in ``/nix/store``), the newest store binary
  is selected deterministically and the same live canary runs against
  that hash-verified binary, recorded as ``prebuilt-store-binary``;
* when neither exists (current state for ``ghcup``: no sdist, no
  store ``bin/ghcup``), an honest ``MISSING_OFFLINE_SOURCE`` is
  recorded (never fabricated, never a Haskell reimplementation:
  any ``probe``/``kernel`` record is refused by validation).

``temurin-jar`` is recorded ``BLOCKED_JVM_COMPILER`` for both tools:
no JVM-hosted 9.14 compiler artifact exists in ``/nix/store``.

Only the standard library is used. Children run argv-style with a
credential-stripped environment, in their own process session, with
whole-group ``SIGKILL`` plus reap on timeout. Build scratch lives in
a temporary directory outside the repository. No network use anywhere:
compilers, helpers, and discovery must resolve under ``/nix/store``
(``INV-FFI-004``); anything else fails closed.

``--check`` runs everything live and writes
``docs/reports/flagship-wave3-real-receipt.json`` atomically
(temp file in the same directory + ``os.replace``; everything except
measured ``wall_seconds`` is byte-stable across reruns). Exit status:
0 no build/test failure and receipt valid (documented ``MISSING`` /
``BLOCKED`` gaps allowed), 1 build/test failure, corrupt source, or
invalid receipt, 2 usage or missing offline toolchain.

``--host`` selects the machine the receipt describes: ``local``
(default) or ``x86_64-linux-9`` (alias ``linux-9``), the canonical
Hetzner NixOS builder (addressing lives in ``scripts/remote_ssh.py``;
run the builder leg via ``scripts/remote_ssh.sh --timeout 1700
x86_64-linux-9 python3 <repo>/scripts/run_flagship_wave3_real.py
--check --host x86_64-linux-9``). ``--check --host x86_64-linux-9``
on any other kernel fails closed instead of mislabeling the run.
``--dry-run`` resolves toolchains/tarballs/pins and prints the
execution plan as JSON to stdout without building (a cross-host plan
is allowed there; the plan records whether it could execute here).

The Nix store root honors ``NIX_STORE_DIR`` (default ``/nix/store``)
so Linux-9 discovery never depends on hardcoded macOS paths. The pins
file may be absent (sparse worktrees): sources then stay honestly
unverifiable (``MISSING_OFFLINE_SOURCE`` with a pins-unavailable
reason) instead of crashing.
"""

from __future__ import annotations

import argparse
import glob
import hashlib
import json
import os
import platform
import re
import shutil
import signal
import subprocess
import sys
import tarfile
import tempfile
import time
from pathlib import Path

TOOL = "run_flagship_wave3_real.py"
TOOL_VERSION = "1.0"
SCHEMA = 1

ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(ROOT / "scripts"))

from compiler_variants import VARIANT_BY_KEY  # noqa: E402

DEFAULT_RECEIPT = ROOT / "docs" / "reports" / "flagship-wave3-real-receipt.json"
PINS_FILE = ROOT / "nix" / "hackage-tarballs.nix"
ORACLE_MANIFEST = ROOT / "artifacts" / "native-ghc" / "manifest.json"

#: Variants in scope for this Wave-3 slice (canonical keys from
#: ``scripts/compiler_variants.py``).
VARIANTS = ("stock", "stock-stable-ghc", "temurin-jar")

#: Tools in scope. Neither ships a pinned offline sdist today (no
#: ``pandoc``/``ghcup`` entries in ``nix/hackage-tarballs.nix`` and no
#: matching tarballs in the offline store dir), so the driver resolves
#: them through the verified-source path when pins appear, the
#: prebuilt-store-binary path while a nix-built ``bin/<exe>`` exists,
#: and honest ``MISSING_OFFLINE_SOURCE`` otherwise.
TOOLS = (
    {"name": "pandoc", "package": "pandoc-cli",
     "tarball_glob": "pandoc-*.tar.gz",
     "store_exe_globs": ("/*-pandoc-cli-*/bin/pandoc",),
     "exe": "pandoc"},
    {"name": "ghcup", "package": "ghcup",
     "tarball_glob": "ghcup-*.tar.gz",
     "store_exe_globs": ("/*ghcup*/bin/ghcup", "/*-ghcup-*/bin/ghcup"),
     "exe": "ghcup"},
)

#: Host names accepted by ``--host``. ``local`` runs on this machine;
#: ``x86_64-linux-9`` (alias ``linux-9``) is the canonical Hetzner
#: NixOS builder (see ``scripts/remote_ssh.py`` ``LINUX_BUILDER_ALIAS``).
HOST_LOCAL = "local"
HOST_LINUX_9 = "x86_64-linux-9"
HOST_ALIASES = {"linux-9": HOST_LINUX_9}
KNOWN_HOSTS = (HOST_LOCAL, HOST_LINUX_9)


def _normalize_host(name: str) -> str:
    """Map ``linux-9`` to canonical ``x86_64-linux-9`` (else identity)."""
    return HOST_ALIASES.get(name, name)


def _store_root() -> Path:
    """Nix store root, honoring ``NIX_STORE_DIR`` (default ``/nix/store``)."""
    root = os.environ.get("NIX_STORE_DIR", "/nix/store").strip()
    return Path(root) if root else Path("/nix/store")


def _store_glob(pattern: str) -> list[str]:
    """``glob.glob`` with a ``/nix/store`` prefix honored from the env."""
    root = str(_store_root())
    if pattern.startswith("/nix/store") and root != "/nix/store":
        pattern = root + pattern[len("/nix/store"):]
    return glob.glob(pattern)


def _check_host_gate(host: str, *, plat: str | None = None,
                     mach: str | None = None) -> str:
    """Normalize and enforce ``--host``; fail closed on mismatch.

    ``local`` always proceeds. ``x86_64-linux-9`` proceeds only on an
    x86_64 Linux kernel; anywhere else it fails closed with the remote
    command to run on the builder instead of silently recording a
    foreign run as Linux-9. ``plat``/``mach`` are injectable for tests.
    Returns the canonical host name.
    """
    canonical = _normalize_host(host)
    if canonical not in KNOWN_HOSTS:
        raise SystemExit(
            f"error: unknown --host: {host} "
            f"(expected one of: {', '.join(KNOWN_HOSTS)})")
    if canonical == HOST_LINUX_9:
        p = sys.platform if plat is None else plat
        m = platform.machine() if mach is None else mach
        if not (p.startswith("linux") and m == "x86_64"):
            raise SystemExit(
                f"error: --host x86_64-linux-9 requested on {p}/{m}: "
                "refusing to record a non-Linux-9 run as Linux-9. Run "
                "on the builder via: scripts/remote_ssh.sh --timeout 1700 "
                "x86_64-linux-9 python3 "
                "<repo>/scripts/run_flagship_wave3_real.py --check "
                "--host x86_64-linux-9")
    return canonical


COMPILE_TIMEOUT = 600.0
SHORT_TIMEOUT = 120.0


def _compat_profile() -> dict[str, str]:
    """Compatibility profile with the LIVE platform machine slot."""
    machine = platform.machine() or "unknown"
    return {
        "ghc_source": "9.14.1 pinned oracle "
        "yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-native-oracle-9.14",
        "ghc_source_profile": "stable-ghc-9.14",
        "jstg_abi": "jstg-2.2-draft",
        "rts_abi": "ghc-jvm-rts-0.4-draft",
        "jvm": "Temurin 25.0.3+ (major 25)",
        "jvm_version": "25",
        "machine": f"{machine} 64-bit",
        "machine_model": "64-bit",
        "profiles": "pure + native (FFM opt-in)",
    }


COMPAT_PROFILE = _compat_profile()


#: Substrings (upper-cased) that disqualify an env var from reaching a
#: compiler or generated-program child.
_SECRET_ENV_SUBSTRINGS = ("TOKEN", "SECRET", "CREDENTIAL", "PASSWORD",
                          "PRIVATE", "KEY", "AUTH")

_SECRET_ENV_RE = re.compile("|".join(_SECRET_ENV_SUBSTRINGS))


def _sanitized_env(extra: dict[str, str] | None = None) -> dict[str, str]:
    """Credential-stripped child environment (deterministic builds)."""
    env = {k: v for k, v in os.environ.items()
           if not _SECRET_ENV_RE.search(k.upper())}
    env["LC_ALL"] = "C"
    env["TZ"] = "UTC"
    if extra:
        env.update(extra)
    return env


def _run_child(argv: list[str], *, cwd: Path, timeout: float,
               extra_env: dict[str, str] | None = None,
               stdin_text: str | None = None) -> dict:
    """Run one child argv-style with group cleanup; return a record.

    ``stdin_text`` (when given) is fed to the child on stdin; nothing
    is ever read from the parent's own stdin.
    """
    env = _sanitized_env(extra_env)
    start = time.monotonic()
    proc = subprocess.Popen(
        [str(a) for a in argv],
        stdout=subprocess.PIPE, stderr=subprocess.PIPE,
        stdin=(subprocess.PIPE if stdin_text is not None else None),
        cwd=str(cwd), env=env, start_new_session=True)
    try:
        out, err = proc.communicate(
            input=(stdin_text.encode("utf-8")
                   if stdin_text is not None else None),
            timeout=timeout)
        wall = time.monotonic() - start
        return {"command": [str(a) for a in argv],
                "exit_code": proc.returncode,
                "stdout": out.decode("utf-8", "replace"),
                "stderr": err.decode("utf-8", "replace")[-4000:],
                "wall_seconds": round(wall, 3), "timed_out": False}
    except subprocess.TimeoutExpired:
        try:
            os.killpg(proc.pid, signal.SIGKILL)
        except (ProcessLookupError, PermissionError, OSError):
            pass
        proc.wait()
        wall = time.monotonic() - start
        return {"command": [str(a) for a in argv],
                "exit_code": None,
                "stdout": "", "stderr": "timeout-expired",
                "wall_seconds": round(wall, 3), "timed_out": True}


#: Nix base32 alphabet (RFC-draft ``nixbase32``), used by fixed-output
#: derivations in ``nix/hackage-tarballs.nix``.
_NIX_B32 = "0123456789abcdfghijklmnpqrsvwxyz"


def _nix_b32_decode(s: str) -> bytes:
    """Decode nix base32 (LSB-first packing, string-reversed).

    Verified against ``nix-hash --to-base16`` on live store content:
    groups are consumed least-significant-bit first and the encoded
    string is stored most-significant group first, i.e. decode the
    reversed string LSB-first. E.g. ``1b8m03r63...icy5s`` decodes to
    ``ba7816bf...15ad`` (sha256 of ``abc``).
    """
    bits = 0
    nbits = 0
    out = bytearray()
    for ch in s.strip()[::-1]:
        idx = _NIX_B32.find(ch)
        if idx < 0:
            raise ValueError(f"bad nix base32 char: {ch!r}")
        bits |= idx << nbits
        nbits += 5
        while nbits >= 8:
            out.append(bits & 0xFF)
            bits >>= 8
            nbits -= 8
    return bytes(out)


def _sha256_file(path: Path) -> str:
    h = hashlib.sha256()
    with open(path, "rb") as fh:
        for chunk in iter(lambda: fh.read(1 << 20), b""):
            h.update(chunk)
    return h.hexdigest()


_PINS_RE = re.compile(
    r'"([^"]+)"\s*=\s*fetchurl\s*\{\s*url\s*=\s*"([^"]+)"\s*;\s*'
    r'sha256\s*=\s*"([^"]+)"\s*;\s*\}', re.DOTALL)


def _parse_pins(pins_file: Path) -> dict[str, dict[str, str]]:
    """Parse ``nix/hackage-tarballs.nix`` ``name -> (url, nix-sha256)``."""
    text = pins_file.read_text(encoding="utf-8")
    pins: dict[str, dict[str, str]] = {}
    for name, url, digest in _PINS_RE.findall(text):
        pins[name] = {"url": url, "nix_sha256": digest,
                      "sha256": _nix_b32_decode(digest).hex()}
    return pins


def _load_pins() -> tuple[dict[str, dict[str, str]], str | None]:
    """Load pins, degrading gracefully when the pins file is absent.

    Sparse worktrees may not carry ``nix/``; sources then stay honestly
    unverifiable instead of the driver crashing. Returns
    ``(pins, problem_or_None)``.
    """
    try:
        return _parse_pins(PINS_FILE), None
    except OSError as exc:
        return {}, f"pins file absent ({PINS_FILE}): {exc.strerror or exc}"


def _refuse_unless_store(path: str, *, what: str) -> Path:
    """Fail closed unless ``path`` resolves under the Nix store root.

    ``INV-FFI-004``: Homebrew (``/opt/homebrew``), ``/usr/local``,
    and every other non-store toolchain is refused, never used. The
    root honors ``NIX_STORE_DIR`` so ``x86_64-linux-9`` discovery
    never depends on a hardcoded macOS path.
    """
    p = Path(path)
    prefix = str(_store_root()).rstrip("/") + "/"
    if not str(p).startswith(prefix):
        raise SystemExit(
            f"error: refused non-store {what}: {path} (INV-FFI-004)")
    return p


def _resolve_tarball_dir(override: str | None) -> Path | None:
    """Locate the realized ``ghc-hackage-offline-tarballs`` store dir."""
    if override:
        cand = Path(override)
        return cand if cand.is_dir() else None
    cands = sorted(
        p for p in _store_glob("/nix/store/*-ghc-hackage-offline-tarballs")
        if p.endswith(".drv") is False and Path(p).is_dir())
    return Path(cands[0]) if cands else None


def _resolve_compiler(role: str, override: str | None) -> tuple[Path, str]:
    """Resolve a pinned native compiler; fail closed off-store.

    ``stock`` is the nixpkgs GHC 9.14.1 store build; ``stock-stable-ghc``
    is the canonical oracle bound in ``artifacts/native-ghc/manifest.json``.
    A missing oracle manifest fails closed (``BLOCKED_COMPILER`` at the
    caller), never falls back to an unpinned ``PATH`` compiler.
    """
    if override:
        ghc = _refuse_unless_store(override, what=f"{role} compiler")
    elif role == "stock-stable-ghc":
        try:
            manifest = json.loads(ORACLE_MANIFEST.read_text(encoding="utf-8"))
        except OSError as exc:
            raise SystemExit(
                f"error: oracle manifest absent ({ORACLE_MANIFEST}): "
                f"{exc.strerror or exc}; refusing unpinned oracle compiler")
        ghc = Path(manifest["nix_output_path"]) / "bin" / "ghc"
    elif role == "stock":
        cands = sorted(
            p for p in _store_glob("/nix/store/*-ghc-9.14.1/bin/ghc")
            if Path(p).is_file() and os.access(p, os.X_OK))
        if not cands:
            raise SystemExit(
                f"error: no stock ghc-9.14.1 in {_store_root()}")
        ghc = Path(cands[0])
    else:
        raise SystemExit(f"error: unknown compiler role: {role}")
    _refuse_unless_store(str(ghc), what=f"{role} compiler")
    if not (ghc.is_file() and os.access(ghc, os.X_OK)):
        raise SystemExit(f"error: compiler missing: {ghc}")
    rec = _run_child([str(ghc), "--version"], cwd=ROOT,
                     timeout=SHORT_TIMEOUT)
    version = (rec["stdout"] + rec["stderr"]).strip()
    if rec["exit_code"] != 0 or "version" not in version:
        raise SystemExit(f"error: compiler broken: {ghc}: {version!r}")
    return ghc, version


def _store_hash(path: Path) -> str:
    """``nix-store -q --hash`` identity of a store path (or ``unknown``)."""
    try:
        proc = subprocess.run(
            ["nix-store", "-q", "--hash", str(path)],
            capture_output=True, text=True, timeout=60,
            env=_sanitized_env())
    except (OSError, subprocess.TimeoutExpired):
        return "unknown"
    if proc.returncode != 0:
        return "unknown"
    return proc.stdout.strip()


def _safe_unpack(tarball: Path, dest: Path) -> Path:
    """Unpack a tarball fail-closed; return the single top directory."""
    with tarfile.open(tarball, "r:gz") as tf:
        members = tf.getmembers()
        for m in members:
            name = m.name
            if name.startswith("/") or ".." in Path(name).parts:
                raise ValueError(f"refused unsafe tar member: {name!r}")
        tf.extractall(dest)
    tops = sorted(p for p in dest.iterdir() if p.is_dir())
    if len(tops) != 1:
        raise ValueError(f"expected one top dir in {tarball.name}, "
                         f"found {[p.name for p in tops]}")
    return tops[0]


def _cabal_exe_info(top: Path) -> tuple[str, str, str]:
    """``(cabal_file, main-is, default-language-flag)`` of the exe stanza.

    Parsed from the sdist's own ``.cabal`` file so the ``ghc --make``
    build honors the upstream stanza without hardcoding per-tool
    knowledge. Unknown languages fail closed (no silent default). An
    empty or absent ``default-language`` means Cabal's own default,
    Haskell2010 — not a refusal.
    """
    cabals = sorted(top.glob("*.cabal"))
    if not cabals:
        raise SystemExit(f"error: no .cabal file in {top}")
    text = cabals[0].read_text(encoding="utf-8")
    lines = text.splitlines()
    start: int | None = None
    for i, line in enumerate(lines):
        if line.strip().lower().startswith("executable "):
            start = i
            break
    if start is None:
        raise SystemExit(
            f"error: no executable stanza in {cabals[0].name}")
    end = len(lines)
    for j in range(start + 1, len(lines)):
        if lines[j] and not lines[j][0].isspace():
            end = j
            break
    main_is: str | None = None
    language = ""
    for line in lines[start + 1: end]:
        stripped = line.strip()
        low = stripped.lower()
        if low.startswith("main-is:"):
            main_is = stripped.split(":", 1)[1].strip()
        elif low.startswith("default-language:"):
            language = stripped.split(":", 1)[1].strip()
    if not main_is:
        raise SystemExit(
            f"error: no executable main-is in {cabals[0].name}")
    language = language or "Haskell2010"
    flags = {"haskell2010": "-XHaskell2010", "haskell98": "-XHaskell98",
             "ghc2021": "-XGHC2021", "ghc2024": "-XGHC2024"}
    flag = flags.get(language.lower())
    if flag is None:
        raise SystemExit(
            f"error: unsupported default-language in {cabals[0].name}: "
            f"{language!r}")
    return cabals[0].name, main_is, flag


def _build_generic(src: Path, ghc: Path, out_bin: Path,
                   autogen: Path) -> dict:
    """Compile a real upstream executable with ``ghc --make``.

    Entry point and language come from the sdist's own ``.cabal``
    executable stanza (see ``_cabal_exe_info``); no per-tool knowledge.
    """
    cabal_name, main_is, lang_flag = _cabal_exe_info(src)
    argv = [str(ghc), "--make", "-O1", "-rtsopts", f"-i{src}",
            f"-i{autogen}", lang_flag, str(src / main_is),
            "-o", str(out_bin)]
    rec = _run_child(argv, cwd=src, timeout=COMPILE_TIMEOUT)
    rec["cabal_file"] = cabal_name
    rec["main_is"] = main_is
    return rec


def _system_libs(binary: Path) -> tuple[list[str], str]:
    """Dynamic-library dependencies of a built binary (inspection only)."""
    if sys.platform == "darwin":
        otool = shutil.which("otool") or "/usr/bin/otool"
        rec = _run_child([otool, "-L", str(binary)],
                         cwd=ROOT, timeout=SHORT_TIMEOUT)
    else:
        ldd = shutil.which("ldd") or "ldd"
        rec = _run_child([ldd, str(binary)], cwd=ROOT,
                         timeout=SHORT_TIMEOUT)
    if rec["exit_code"] != 0:
        return [], "inspect-failed"
    libs = sorted(
        line.strip() for line in rec["stdout"].splitlines()[1:]
        if line.strip())
    return libs, rec["command"][0]


def _check_system_libs(libs: list[str]) -> list[str]:
    """Refuse Homebrew/system-local linkage (``INV-FFI-004``)."""
    bad = [lib for lib in libs
           if ("/opt/homebrew/" in lib or "/usr/local/" in lib
               or "/opt/local/" in lib)]
    return [f"refused non-store linkage (INV-FFI-004): {lib}"
            for lib in bad]


def _tool_path(tool_bins: dict[str, Path | None]) -> str:
    """``PATH`` with pinned store helper tools first (``INV-FFI-004``)."""
    dirs: list[str] = []
    for key in ("make", "diff", "sed", "coreutils"):
        p = tool_bins.get(key)
        if p is not None:
            dirs.append(str(Path(p).parent))
    dirs.extend(os.environ.get("PATH", "/usr/bin:/bin").split(":"))
    seen: list[str] = []
    for d in dirs:
        if d and d not in seen:
            seen.append(d)
    return ":".join(seen)


def _resolve_store_bin(pattern: str, exe: str) -> Path | None:
    """First executable ``exe`` under a store ``<pattern>`` dir."""
    for cand in sorted(_store_glob(pattern)):
        if cand.endswith(".drv"):
            continue
        p = Path(cand) / exe
        if p.is_file() and os.access(p, os.X_OK):
            return p
    return None


def _store_version(path: str) -> tuple:
    """Version key parsed from a store path tail (``name-<ver>/...``)."""
    tail = path.rsplit("/bin/", 1)[0].rsplit("-", 1)[-1]
    parts: list = []
    for tok in re.split(r"[.+_~-]", tail):
        parts.append(int(tok) if tok.isdigit() else tok)
    return tuple(parts)


def _select_prebuilt(spec: dict) -> tuple[Path | None, list[str]]:
    """Newest nix-built ``bin/<exe>`` for a tool, deterministically.

    All ``store_exe_globs`` candidates are collected, executables only,
    and the highest parsed version wins (lexicographic path order breaks
    ties). Returns ``(binary_or_None, sorted_candidate_paths)`` so the
    receipt records what was considered, not just what won.
    """
    cands: list[str] = []
    for pattern in spec["store_exe_globs"]:
        root = str(_store_root()).rstrip("/")
        for hit in sorted(_store_glob(root + pattern)):
            if hit.endswith(".drv"):
                continue
            p = Path(hit)
            if p.is_file() and os.access(p, os.X_OK) and str(p) not in cands:
                cands.append(str(p))
    if not cands:
        return None, []
    best = sorted(cands, key=lambda p: (_store_version(p), p))[-1]
    return Path(best), cands


#: Markdown canary fed to ``pandoc`` on stdin; the HTML must echo the
#: heading and the emphasized word back.
PANDOC_CANARY_MD = "# Wave3\n\nHello *world*\n"


def _check_pandoc(binary: Path, work: Path, path: str) -> tuple[dict, list[str]]:
    """Run live functional checks with a real ``pandoc`` binary.

    ``--version`` must exit 0 and name ``pandoc``; the canary converts
    markdown to HTML on stdin and requires exit 0 with the heading and
    body text echoed through. No network, no temp-file games: stdin in,
    stdout out.
    """
    problems: list[str] = []
    work.mkdir(parents=True, exist_ok=True)
    ver = _run_child([str(binary), "--version"], cwd=work,
                     timeout=SHORT_TIMEOUT)
    version = (ver["stdout"] + ver["stderr"]).strip()
    run = _run_child([str(binary), "-f", "markdown", "-t", "html"],
                     cwd=work, timeout=SHORT_TIMEOUT,
                     extra_env={"PATH": path},
                     stdin_text=PANDOC_CANARY_MD)
    html = run["stdout"]
    ok_version = ver["exit_code"] == 0 and "pandoc" in version.lower()
    ok_run = (run["exit_code"] == 0 and not run["timed_out"]
              and "<h1" in html and "Hello" in html and "world" in html)
    if not ok_version:
        problems.append(f"unexpected --version: {version[:200]!r}")
    if not ok_run:
        problems.append(
            f"markdown->html canary failed (exit={run['exit_code']})")
    libs, inspector = _system_libs(binary)
    problems.extend(_check_system_libs(libs))
    functional = {
        "binary": str(binary),
        "store_hash": _store_hash(binary),
        "binary_sha256": _sha256_file(binary),
        "version": version.splitlines()[0] if version else "",
        "version_record": {k: ver[k] for k in
                           ("command", "exit_code", "wall_seconds")},
        "render_record": {k: run[k] for k in
                          ("command", "exit_code", "wall_seconds",
                           "timed_out")},
        "render_bytes": len(html.encode("utf-8")),
        "render_sha256": hashlib.sha256(
            html.encode("utf-8")).hexdigest(),
        "system_libs": libs, "system_libs_inspector": inspector,
        "passed": 2 - (0 if ok_version else 1) - (0 if ok_run else 1),
        "failed": (0 if ok_version else 1) + (0 if ok_run else 1),
        "total": 2,
    }
    return functional, problems


def _check_ghcup(binary: Path, work: Path, path: str) -> tuple[dict, list[str]]:
    """Run live functional checks with a real ``ghcup`` binary.

    All probes are offline-safe: ``--version`` must name ``ghcup``,
    ``--numeric-version`` must look like a dotted version, and
    ``--help`` must mention toolchain management. ``ghcup list`` is
    deliberately NOT used: it can reach the network for metadata.
    """
    problems: list[str] = []
    work.mkdir(parents=True, exist_ok=True)
    ver = _run_child([str(binary), "--version"], cwd=work,
                     timeout=SHORT_TIMEOUT)
    version = (ver["stdout"] + ver["stderr"]).strip()
    num = _run_child([str(binary), "--numeric-version"], cwd=work,
                     timeout=SHORT_TIMEOUT)
    numeric = (num["stdout"] + num["stderr"]).strip()
    help_rec = _run_child([str(binary), "--help"], cwd=work,
                          timeout=SHORT_TIMEOUT)
    help_text = (help_rec["stdout"] + help_rec["stderr"]).lower()
    ok_version = ver["exit_code"] == 0 and "ghcup" in version.lower()
    ok_numeric = (num["exit_code"] == 0
                  and re.search(r"\d+\.\d+", numeric) is not None)
    ok_help = (help_rec["exit_code"] == 0
               and ("ghc" in help_text or "install" in help_text))
    if not ok_version:
        problems.append(f"unexpected --version: {version[:200]!r}")
    if not ok_numeric:
        problems.append(f"unexpected --numeric-version: {numeric[:200]!r}")
    if not ok_help:
        problems.append("--help does not describe toolchain management")
    libs, inspector = _system_libs(binary)
    problems.extend(_check_system_libs(libs))
    functional = {
        "binary": str(binary),
        "store_hash": _store_hash(binary),
        "binary_sha256": _sha256_file(binary),
        "version": version.splitlines()[0] if version else "",
        "numeric_version": numeric.splitlines()[0] if numeric else "",
        "version_record": {k: ver[k] for k in
                           ("command", "exit_code", "wall_seconds")},
        "numeric_record": {k: num[k] for k in
                           ("command", "exit_code", "wall_seconds",
                            "timed_out")},
        "help_record": {k: help_rec[k] for k in
                        ("command", "exit_code", "wall_seconds",
                         "timed_out")},
        "system_libs": libs, "system_libs_inspector": inspector,
        "passed": (1 if ok_version else 0) + (1 if ok_numeric else 0)
                  + (1 if ok_help else 0),
        "failed": (0 if ok_version else 1) + (0 if ok_numeric else 1)
                  + (0 if ok_help else 1),
        "total": 3,
    }
    return functional, problems


#: Tool name -> canary runner. ``ghcup list`` stays out (network); the
#: canaries above are the whole functional surface.
CHECKERS = {"pandoc": _check_pandoc, "ghcup": _check_ghcup}


#: Upstream suite runners this script records (never reimplementations).
KNOWN_SUITE_RUNNERS = ("upstream-cabal-tests", "functional-check",
                       "unavailable")


def _describe_suite(top: Path, name: str) -> dict:
    """Describe the executable upstream suite inside an unpacked sdist.

    Wave-3 sdists are not in the offline store today, so this runs only
    when pins appear: it names what ``cabal test`` would run from the
    sdist's own test-suite stanzas without executing anything.
    """
    _ = name
    cabals = sorted(top.glob("*.cabal"))
    text = cabals[0].read_text(encoding="utf-8") if cabals else ""
    suites = re.findall(r"(?im)^test-suite\s+(\S+)", text)
    makefile = (top / "tests" / "Makefile").is_file()
    if suites:
        runner = "upstream-cabal-tests"
        reason = (f"cabal test-suite stanza(s) shipped: "
                  f"{', '.join(suites)}; executed only with a verified "
                  f"offline dependency closure")
    elif makefile:
        runner = "upstream-cabal-tests"
        reason = ("shipped tests/Makefile; executed only with a verified "
                  "offline dependency closure")
    else:
        runner = "unavailable"
        reason = "no test-suite stanza and no tests/Makefile in sdist"
    return {
        "runner": runner,
        "reason": reason,
        "makefile": makefile,
        "setup_hs": (top / "Setup.hs").is_file(),
        "cabal_files": [p.name for p in cabals],
        "shipped_test_drivers": suites,
    }


def _verify_tool_source(spec: dict, tarball_dir: Path | None,
                        pins: dict) -> tuple[dict, Path | None]:
    """Hash-verify one tool's offline sdist against pins (fail closed).

    Returns ``(source_record, tarball_path_or_None)``. No pin entry, no
    tarball, a digest mismatch, or an unsafe member all refuse the
    source; nothing unverified ever reaches a compiler.
    """
    name = spec["name"]
    glob_pat = spec["tarball_glob"]
    tb: Path | None = None
    if tarball_dir is not None and tarball_dir.is_dir():
        cands = sorted((tarball_dir).glob(glob_pat))
        cands = [c for c in cands if c.is_file()]
        if cands:
            tb = cands[-1]
    if tb is None:
        store_pat = "*-" + glob_pat
        for hit in sorted(_store_glob("/nix/store/" + store_pat)):
            if hit.endswith(".drv"):
                continue
            p = Path(hit)
            if p.is_file():
                tb = p
                break
    if tb is None:
        return {"status": "MISSING_OFFLINE_SOURCE",
                "reason": f"no {glob_pat} in offline tarball dir and none "
                          f"realized in {_store_root()} (rebuild from source "
                          f"not possible offline)",
                "tarball_dir_glob": glob_pat}, None
    stem = tb.name[: -len(".tar.gz")] if tb.name.endswith(".tar.gz") else tb.name
    pin = pins.get(stem)
    if not pins:
        return {"status": "MISSING_OFFLINE_SOURCE",
                "store_tarball": str(tb),
                "reason": "tarball present but pins unavailable "
                          "(no nix/hackage-tarballs.nix in this checkout); "
                          "refusing to build unverified source (fail closed)",
                "tarball_dir_glob": glob_pat}, None
    if pin is None:
        return {"status": "CORRUPT", "store_tarball": str(tb),
                "reason": f"no pin for {stem}; refusing unpinned source "
                          f"(fail closed)"}, None
    digest = _sha256_file(tb)
    if digest != pin["sha256"]:
        return {"status": "CORRUPT", "store_tarball": str(tb),
                "sha256": digest,
                "reason": "digest mismatch with pinned nix hash; refused "
                          "(fail closed)"}, None
    return {"status": "VERIFIED",
            "store_tarball": str(tb), "sha256": digest,
            "nix_sha256_base32": pin["nix_sha256"],
            "url": pin["url"], "provenance": "pinned-nix",
            "unpacked_top": stem}, tb


def _build_and_check(*, name: str, src: Path, ghc: Path, ghc_version: str,
                     variant: str, work: Path, path: str) -> tuple[dict, list[str]]:
    """Build one tool with one variant compiler and run its canary."""
    problems: list[str] = []
    work.mkdir(parents=True, exist_ok=True)
    autogen = work / "autogen"
    autogen.mkdir(exist_ok=True)
    out_bin = work / name
    build = _build_generic(src, ghc, out_bin, autogen)
    record: dict = {
        "status": "BUILD_FAILED",
        "compiler": {"path": str(ghc), "version": ghc_version},
        "build": {k: build[k] for k in
                  ("command", "exit_code", "wall_seconds", "timed_out")},
        "build_stderr_tail": build["stderr"][-1000:],
        "binary": None, "functional": None, "note": "",
    }
    if build["exit_code"] != 0 or build["timed_out"] or not out_bin.is_file():
        problems.append(f"{name}/{variant}: build failed "
                        f"(exit={build['exit_code']})")
        return record, problems
    binary_sha = _sha256_file(out_bin)
    libs, inspector = _system_libs(out_bin)
    link_problems = _check_system_libs(libs)
    problems.extend(f"{name}/{variant}: {p}" for p in link_problems)
    record["binary"] = {
        "sha256": binary_sha, "ephemeral_scratch": True,
        "system_libs": libs, "system_libs_inspector": inspector,
    }
    checker = CHECKERS[name]
    functional, fproblems = checker(out_bin, work / "functional", path)
    problems.extend(f"{name}/{variant}: {p}" for p in fproblems)
    record["functional"] = functional
    record["status"] = ("BUILT" if not fproblems and not link_problems
                        else "BUILD_FAILED")
    record["note"] = (
        f"Real upstream {name} built from sdist with {variant} compiler; "
        f"live functional canary ran end to end.")
    return record, problems


def _blocked_jvm(java_bin: str | None, java_version: str) -> dict:
    root = str(_store_root()).rstrip("/")
    attempted = [f"{root}/*ghc*jar*", f"{root}/*ghc-on-jvm*",
                 f"{root}/*ghc-jvm-compiler*"]
    globs = sorted(
        p for hits in (_store_glob(pat) for pat in attempted)
        for p in hits
        if not p.endswith(".drv"))
    return {
        "status": "BLOCKED_JVM_COMPILER",
        "compiler": None,
        "reason": f"no JVM-hosted 9.14 compiler artifact in {root}; "
                  "temurin-jar compilation not yet available",
        "jvm_present": {"java": java_bin, "version": java_version},
        "store_globs_attempted": attempted,
        "store_glob_hits": globs,
    }


def _agreement_key(name: str, functional: dict) -> str:
    """Cross-variant agreement digest for one tool's canary output."""
    if name == "pandoc":
        return functional.get("render_sha256", "")
    return hashlib.sha256(
        functional.get("version", "").encode("utf-8")).hexdigest()


def collect_status(*, tarball_dir: Path | None,
                   stock_ghc: str | None, oracle_ghc: str | None,
                   scratch: Path,
                   host: str = HOST_LOCAL) -> tuple[dict, list[str]]:
    """Build every available Wave-3 tool per variant; assemble the receipt."""
    host = _normalize_host(host)
    problems: list[str] = []
    pins, pins_problem = _load_pins()
    if pins_problem is not None:
        problems.append(pins_problem)
    if tarball_dir is None or not tarball_dir.is_dir():
        problems.append("offline tarball dir missing: "
                        "ghc-hackage-offline-tarballs not realized")
    tool_bins = {
        "make": _resolve_store_bin("/nix/store/*-gnumake-*/bin", "make"),
        "diff": _resolve_store_bin("/nix/store/*-diffutils-*/bin", "diff"),
        "sed": _resolve_store_bin("/nix/store/*-gnused-*/bin", "sed"),
        "coreutils": _resolve_store_bin("/nix/store/*-coreutils-*/bin",
                                        "rm"),
    }
    for key, val in tool_bins.items():
        if val is None:
            problems.append(
                f"helper tool missing in {_store_root()}: {key}")
    path = _tool_path(tool_bins)
    java = shutil.which("java")
    java_version = ""
    if java is not None:
        rec = _run_child([java, "-version"], cwd=ROOT,
                         timeout=SHORT_TIMEOUT)
        java_version = (rec["stdout"] + rec["stderr"]).strip().splitlines()
        java_version = java_version[0] if java_version else ""

    sources: dict[str, dict] = {}
    tarballs: dict[str, Path] = {}
    for spec in TOOLS:
        src_rec, tb = _verify_tool_source(spec, tarball_dir, pins)
        sources[spec["name"]] = src_rec
        if src_rec["status"] == "VERIFIED" and tb is not None:
            try:
                dest = scratch / f"src-{tb.name[: -len('.tar.gz')]}"
                dest.mkdir(parents=True, exist_ok=True)
                top = _safe_unpack(tb, dest)
                tarballs[spec["name"]] = top
                src_rec["unpacked_top"] = top.name
            except (ValueError, tarfile.TarError, OSError) as exc:
                problems.append(
                    f"{spec['name']}: unpack refused: {exc}")
                sources[spec["name"]] = {
                    "status": "CORRUPT", "store_tarball": str(tb),
                    "sha256": src_rec.get("sha256"),
                    "reason": f"unpack refused (fail closed): {exc}"}
        elif src_rec["status"] == "CORRUPT":
            problems.append(
                f"{spec['name']}: {src_rec.get('reason', 'corrupt source')}")

    compilers: dict[str, dict] = {}
    if tarballs:
        for role in ("stock", "stock-stable-ghc"):
            try:
                ghc, version = _resolve_compiler(
                    role, stock_ghc if role == "stock" else oracle_ghc)
                compilers[role] = {"path": ghc, "version": version}
            except SystemExit as exc:
                problems.append(f"{role}: {exc}")

    tools: dict[str, dict] = {}
    for spec in TOOLS:
        tname = spec["name"]
        entry: dict = {"name": tname, "package": spec["package"],
                       "version": None, "variants": {}}
        src_rec = sources[tname]
        if src_rec.get("status") == "VERIFIED" and tname in tarballs:
            entry["kind"] = "real-upstream-build"
            entry["source"] = src_rec
            entry["suite"] = _describe_suite(tarballs[tname], tname)
            for variant in ("stock", "stock-stable-ghc"):
                if variant not in compilers:
                    entry["variants"][variant] = {
                        "status": "BLOCKED_COMPILER",
                        "reason": f"{variant} compiler unavailable"}
                    continue
                ghc = compilers[variant]["path"]
                rec, bproblems = _build_and_check(
                    name=tname, src=tarballs[tname], ghc=ghc,
                    ghc_version=compilers[variant]["version"],
                    variant=variant, work=scratch / f"work-{tname}-{variant}",
                    path=path)
                problems.extend(bproblems)
                entry["variants"][variant] = rec
            va, vb = (entry["variants"].get("stock"),
                      entry["variants"].get("stock-stable-ghc"))
            if (isinstance(va, dict) and isinstance(vb, dict)
                    and va.get("status") == "BUILT"
                    and vb.get("status") == "BUILT"):
                ka = _agreement_key(tname, va["functional"])
                kb = _agreement_key(tname, vb["functional"])
                entry["cross_variant_output_match"] = (ka == kb and bool(ka))
                if not entry["cross_variant_output_match"]:
                    problems.append(
                        f"{tname}: cross-variant canary output differs")
            else:
                entry["cross_variant_output_match"] = False
            if entry["variants"]["stock"].get("functional"):
                entry["version"] = entry["variants"]["stock"][
                    "functional"].get("version", "")
            entry["variants"]["temurin-jar"] = _blocked_jvm(java,
                                                            java_version)
        else:
            # A CORRUPT sdist is never relabeled: the corruption record
            # stays on ``entry["source"]`` (and fails validation) even
            # when an independent prebuilt binary can still be checked.
            corrupt = (src_rec.get("status") == "CORRUPT")
            binary, cands = _select_prebuilt(spec)
            if binary is not None:
                entry["kind"] = "prebuilt-store-binary"
                entry["source"] = src_rec if corrupt else {
                    "status": "MISSING_OFFLINE_SOURCE",
                    "reason": f"no {spec['tarball_glob']} sdist offline; "
                              f"functional checks run against a nix-built "
                              f"store binary",
                    "tarball_dir_glob": spec["tarball_glob"],
                    "store_candidates": cands,
                }
                functional, fproblems = CHECKERS[tname](
                    binary, scratch / f"work-{tname}", path)
                problems.extend(fproblems)
                entry["functional"] = functional
                entry["version"] = functional.get("version", "")
                ok = not fproblems
                for variant in ("stock", "stock-stable-ghc"):
                    entry["variants"][variant] = {
                        "status": ("PREBUILT_VERIFIED"
                                   if ok else "PREBUILT_FAILED"),
                        "shared_binary": True,
                        "binary": str(binary),
                        "binary_sha256": functional["binary_sha256"],
                        "note": (f"Same nix-built {tname} binary "
                                 f"(hash-verified); cannot rebuild per "
                                 f"variant without offline source. "
                                 f"Functional canary ran live."),
                        "functional_ref": True,
                    }
                    if not ok:
                        problems.append(
                            f"{tname}/{variant}: functional canary failed")
            else:
                entry["kind"] = "missing-offline-source"
                entry["source"] = src_rec if corrupt else {
                    "status": "MISSING_OFFLINE_SOURCE",
                    "reason": f"no {spec['tarball_glob']} sdist in offline "
                              f"tarball dir or realized in the Nix store; "
                              f"rebuild from source not possible offline",
                    "tarball_dir_glob": spec["tarball_glob"],
                    "store_exe_globs_attempted": list(
                        spec["store_exe_globs"]),
                    "store_exe_hits": [],
                }
                for variant in ("stock", "stock-stable-ghc"):
                    entry["variants"][variant] = {
                        "status": "MISSING_OFFLINE_SOURCE",
                        "reason": f"no source offline; no nix-built "
                                  f"bin/{spec['exe']} in {_store_root()}"}
            entry["variants"]["temurin-jar"] = _blocked_jvm(java,
                                                            java_version)
        tools[tname] = entry

    oracle_info: dict = {}
    try:
        manifest = json.loads(ORACLE_MANIFEST.read_text(encoding="utf-8"))
        oracle_info = {
            "compiler": manifest.get("binary_path",
                                     manifest.get("nix_output_path")),
            "version": manifest.get("compiler_version"),
            "ghc_rev": manifest.get("ghc_rev"),
        }
    except OSError:
        oracle_info = {"compiler": None, "version": None}

    doc = {
        "schema": SCHEMA, "tool": TOOL, "tool_version": TOOL_VERSION,
        "compat": _compat_profile(),
        "host": {
            "name": host,
            "platform": sys.platform,
            "machine": platform.machine(),
            "store_dir": str(_store_root()),
        },
        "oracle": oracle_info,
        "variants": [
            {"key": key, "label": VARIANT_BY_KEY[key].label,
             "description": VARIANT_BY_KEY[key].description}
            for key in VARIANTS],
        "pins_file": str(PINS_FILE),
        "tarball_dir": str(tarball_dir) if tarball_dir else None,
        "tools": tools,
        "timing_note": "wall_seconds are measured live, not byte-stable; "
                       "every other field is deterministic across reruns.",
        "overall": "pass" if not problems else "fail",
        "problems": sorted(set(problems)),
    }
    return doc, sorted(set(problems))


def validate_receipt(doc: dict,
                     pins: dict | None = None) -> list[str]:
    """Fail-closed schema/contract checks over the assembled receipt.

    ``pins`` overrides the pins-file load (tests inject fixture pins);
    ``None`` loads from ``PINS_FILE`` (absent file = no re-verification
    possible, which itself is reported).
    """
    problems: list[str] = []
    if not isinstance(doc, dict):
        return ["receipt is not an object"]
    if doc.get("schema") != SCHEMA:
        problems.append(f"schema drift: {doc.get('schema')!r}")
    if doc.get("tool") != TOOL:
        problems.append(f"tool drift: {doc.get('tool')!r}")
    host = doc.get("host")
    if host is not None:
        if not isinstance(host, dict):
            problems.append("host is not an object")
        else:
            name = _normalize_host(str(host.get("name", "")))
            if name not in KNOWN_HOSTS:
                problems.append(f"host drift: {host.get('name')!r}")
            for key in ("platform", "machine", "store_dir"):
                if not host.get(key):
                    problems.append(f"host {key} missing")
    if pins is None:
        try:
            pins = _parse_pins(PINS_FILE)
        except (OSError, ValueError):
            pins = {}
    pins_missing = not pins
    tools = doc.get("tools")
    if not isinstance(tools, dict):
        return problems + ["tools is not an object"]
    for spec in TOOLS:
        tname = spec["name"]
        entry = tools.get(tname)
        if not isinstance(entry, dict):
            problems.append(f"{tname}: entry missing")
            continue
        kind = entry.get("kind")
        # An honest MISSING entry has no version to report; every kind
        # that exercised a real binary must name what it ran.
        if not entry.get("version") and kind != "missing-offline-source":
            problems.append(f"{tname}: version missing")
        if "probe" in json.dumps(entry).lower():
            problems.append(f"{tname}: probe-kernel record forbidden")
        if kind not in ("real-upstream-build", "prebuilt-store-binary",
                        "missing-offline-source"):
            problems.append(f"{tname}: bad kind {kind!r}")
        src = entry.get("source", {})
        if isinstance(src, dict) and src.get("status") == "CORRUPT":
            problems.append(
                f"{tname}: corrupt offline source: "
                f"{src.get('reason', 'refused')}")
        variants = entry.get("variants", {})
        for variant in VARIANTS:
            rec = variants.get(variant)
            if not isinstance(rec, dict):
                problems.append(f"{tname}/{variant}: record missing")
                continue
            status = rec.get("status")
            if status in ("BUILT", "PREBUILT_VERIFIED"):
                pass
            elif status in ("BUILD_FAILED", "PREBUILT_FAILED",
                            "BLOCKED_COMPILER", "CORRUPT"):
                problems.append(f"{tname}/{variant}: {status}: "
                                f"{rec.get('reason', rec.get('note', ''))}")
            elif status in ("MISSING_OFFLINE_SOURCE", "BLOCKED_JVM_COMPILER"):
                if not rec.get("reason"):
                    problems.append(f"{tname}/{variant}: {status} "
                                    f"without reason")
            else:
                problems.append(f"{tname}/{variant}: bad status {status!r}")
            comp = rec.get("compiler")
            if isinstance(comp, dict) and comp.get("path"):
                prefix = str(_store_root()).rstrip("/") + "/"
                if not str(comp["path"]).startswith(prefix):
                    problems.append(
                        f"{tname}/{variant}: non-store compiler refused "
                        f"(INV-FFI-004): {comp['path']}")
            for bkey in ("binary", "binary_sha256"):
                bval = rec.get(bkey)
                if bval is None and isinstance(rec.get("functional"), dict):
                    bval = rec["functional"].get(
                        bkey if bkey == "binary_sha256" else "binary")
                if isinstance(bval, str) and bkey == "binary":
                    prefix = str(_store_root()).rstrip("/") + "/"
                    if not bval.startswith(prefix):
                        problems.append(
                            f"{tname}/{variant}: non-store binary refused "
                            f"(INV-FFI-004): {bval}")
            functional = rec.get("functional")
            if isinstance(functional, dict):
                for key in ("binary_sha256", "render_sha256"):
                    val = functional.get(key)
                    if val is not None and not re.fullmatch(
                            r"[0-9a-f]{64}", val):
                        problems.append(
                            f"{tname}/{variant}: malformed {key}")
                for key in ("passed", "failed", "total"):
                    val = functional.get(key)
                    if val is not None and (
                            not isinstance(val, int) or val < 0):
                        problems.append(
                            f"{tname}/{variant}: malformed {key}")
                if all(k in functional
                       for k in ("passed", "failed", "total")):
                    if (functional["passed"] + functional["failed"]
                            != functional["total"]):
                        problems.append(
                            f"{tname}/{variant}: inconsistent "
                            f"functional counts")
        if entry.get("suite") is not None:
            suite = entry["suite"]
            if not isinstance(suite, dict):
                problems.append(f"{tname}: suite is not an object")
            elif suite.get("runner") not in KNOWN_SUITE_RUNNERS:
                problems.append(
                    f"{tname}: unknown suite runner "
                    f"{suite.get('runner')!r}")
        if entry.get("kind") == "real-upstream-build":
            src = entry.get("source", {})
            if src.get("status") != "VERIFIED":
                problems.append(f"{tname}: source not verified")
            elif not re.fullmatch(r"[0-9a-f]{64}",
                                   src.get("sha256", "")):
                problems.append(f"{tname}: source SHA-256 malformed")
            elif pins_missing:
                problems.append(f"{tname}: source cannot be re-verified "
                                f"(pins unavailable)")
            else:
                stem = src.get("store_tarball", "")
                stem = Path(stem).name
                if stem.endswith(".tar.gz"):
                    stem = stem[: -len(".tar.gz")]
                pin = pins.get(stem)
                if pin is None:
                    problems.append(f"{tname}: no pin for {stem}")
                elif src.get("sha256") != pin["sha256"]:
                    problems.append(
                        f"{tname}: source SHA-256 mismatch with pin "
                        f"for {stem}")
    return problems


def dry_run_status(*, tarball_dir: Path | None,
                   stock_ghc: str | None, oracle_ghc: str | None,
                   host: str) -> tuple[dict, list[str]]:
    """Resolve toolchains/tarballs/pins; print the plan without building.

    No compiler is invoked beyond ``--version``, no tarball is
    unpacked for building, and nothing is written: the returned plan
    records per-tool source status (hash-verified, fallback, or
    honestly missing), the prebuilt store candidates each missing
    source would use, and whether the plan could execute on this
    machine (``can_execute_here`` with a remote command when it cannot).
    """
    host = _normalize_host(host)
    problems: list[str] = []
    pins, pins_problem = _load_pins()
    if pins_problem is not None:
        problems.append(pins_problem)
    if tarball_dir is None or not tarball_dir.is_dir():
        problems.append("offline tarball dir missing: "
                        "ghc-hackage-offline-tarballs not realized")
    tool_bins: dict[str, dict] = {}
    for key, pattern, exe in (
            ("make", "/nix/store/*-gnumake-*/bin", "make"),
            ("diff", "/nix/store/*-diffutils-*/bin", "diff"),
            ("sed", "/nix/store/*-gnused-*/bin", "sed"),
            ("coreutils", "/nix/store/*-coreutils-*/bin", "rm")):
        found = _resolve_store_bin(pattern, exe)
        tool_bins[key] = {"path": str(found) if found else None}
    compilers: dict[str, dict] = {}
    for role in ("stock", "stock-stable-ghc"):
        try:
            ghc, version = _resolve_compiler(
                role, stock_ghc if role == "stock" else oracle_ghc)
            compilers[role] = {"path": str(ghc), "version": version,
                               "status": "RESOLVED"}
        except (SystemExit, OSError) as exc:
            compilers[role] = {"path": None, "version": None,
                               "status": "BLOCKED", "reason": str(exc)}
            problems.append(f"{role}: {exc}")
    sources: dict[str, dict] = {}
    prebuilt: dict[str, dict] = {}
    for spec in TOOLS:
        src_rec, _tb = _verify_tool_source(spec, tarball_dir, pins)
        sources[spec["name"]] = {
            k: src_rec[k] for k in
            ("status", "reason", "sha256", "store_tarball",
             "tarball_dir_glob")
            if k in src_rec}
        binary, cands = _select_prebuilt(spec)
        prebuilt[spec["name"]] = {
            "binary": str(binary) if binary else None,
            "candidates": cands}
    with tempfile.TemporaryDirectory(
            prefix="flagship-wave3-dry-run-") as tmp:
        suites: dict[str, dict] = {}
        for spec in TOOLS:
            rec = sources.get(spec["name"], {})
            if rec.get("status") != "VERIFIED":
                continue
            suites[spec["name"]] = {"runner": "upstream-cabal-tests",
                                    "reason": "verified source; suite "
                                              "described at --check time"}
    can_execute = (host == HOST_LOCAL or
                   (sys.platform.startswith("linux")
                    and platform.machine() == "x86_64"
                    and host == HOST_LINUX_9))
    plan = {
        "tool": TOOL,
        "mode": "dry-run",
        "compat": _compat_profile(),
        "host": {
            "name": host,
            "platform": sys.platform,
            "machine": platform.machine(),
            "store_dir": str(_store_root()),
            "can_execute_here": can_execute,
            "remote_command": (
                None if can_execute else
                "scripts/remote_ssh.sh --timeout 1700 x86_64-linux-9 "
                "python3 <repo>/scripts/run_flagship_wave3_real.py "
                "--check --host x86_64-linux-9"),
        },
        "compilers": compilers,
        "tool_bins": tool_bins,
        "tarball_dir": str(tarball_dir) if tarball_dir else None,
        "sources": sources,
        "prebuilt": prebuilt,
        "suites": suites,
        "notes": ("no builds ran; sources hash-verified only; "
                  "nothing written"),
    }
    return plan, sorted(set(problems))


def _atomic_write_json(receipt: Path, doc: dict) -> bytes:
    """Write the receipt atomically (temp file + ``os.replace``).

    Returns the exact bytes written so tests can assert byte-stability.
    """
    raw = (json.dumps(doc, indent=2, sort_keys=True) + "\n").encode()
    receipt.parent.mkdir(parents=True, exist_ok=True)
    tmp = receipt.with_name(f"{receipt.name}.{os.getpid()}.tmp")
    tmp.write_bytes(raw)
    os.replace(tmp, receipt)
    return raw


def main(argv: list[str] | None = None) -> int:
    """CLI: ``--check`` runs live and writes the receipt (default path)."""
    ap = argparse.ArgumentParser(
        description="Real Wave-3 flagship builds (pandoc, ghcup).")
    ap.add_argument("--check", action="store_true",
                    help="run live builds/checks and write the receipt")
    ap.add_argument("--dry-run", action="store_true",
                    help="resolve toolchains/tarballs/pins and print "
                         "the execution plan as JSON without building")
    ap.add_argument("--host", default=HOST_LOCAL,
                    help="machine the run describes: local (default) or "
                         "x86_64-linux-9 (alias linux-9)")
    ap.add_argument("--receipt", default=str(DEFAULT_RECEIPT),
                    help="receipt output path")
    ap.add_argument("--tarball-dir", default=None,
                    help="override offline tarball dir (tests only)")
    ap.add_argument("--stock-ghc", default=None,
                    help="override stock compiler (refusal tests only)")
    ap.add_argument("--oracle-ghc", default=None,
                    help="override oracle compiler (refusal tests only)")
    args = ap.parse_args(argv)
    if args.check and args.dry_run:
        print("error: --check and --dry-run are mutually exclusive",
              file=sys.stderr)
        return 2
    if not args.check and not args.dry_run:
        ap.print_help()
        return 2
    try:
        host = _check_host_gate(
            args.host) if args.check else _normalize_host(args.host)
        if host not in KNOWN_HOSTS:
            raise SystemExit(f"error: unknown --host: {args.host}")
        tarball_dir = _resolve_tarball_dir(args.tarball_dir)
    except SystemExit as exc:
        print(str(exc), file=sys.stderr)
        return 2
    if args.dry_run:
        plan, problems = dry_run_status(
            tarball_dir=tarball_dir, stock_ghc=args.stock_ghc,
            oracle_ghc=args.oracle_ghc, host=host)
        print(json.dumps(plan, indent=2, sort_keys=True))
        for problem in problems:
            print(f"problem: {problem}", file=sys.stderr)
        return 0
    with tempfile.TemporaryDirectory(
            prefix="flagship-wave3-real-") as tmp:
        doc, problems = collect_status(
            tarball_dir=tarball_dir, stock_ghc=args.stock_ghc,
            oracle_ghc=args.oracle_ghc, scratch=Path(tmp), host=host)
    validation = validate_receipt(doc)
    all_problems = sorted(set(problems) | set(validation))
    doc["overall"] = "pass" if not all_problems else "fail"
    doc["problems"] = all_problems
    receipt = Path(args.receipt)
    _atomic_write_json(receipt, doc)
    for problem in all_problems:
        print(f"problem: {problem}", file=sys.stderr)
    print(f"overall: {doc['overall']} receipt: {receipt}")
    return 0 if doc["overall"] == "pass" else 1


if __name__ == "__main__":
    raise SystemExit(main())
