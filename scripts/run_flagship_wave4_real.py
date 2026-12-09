#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Real Wave-4 flagship builds + sanity-canary driver (``simplex-chat``, ``cardano-node``).

Track ``flagship-apps`` Wave 4 (``INV-FFI-004``): drives the real
upstream ``simplex-chat`` (``6.2.0``, per the ecosystem closure pins)
and ``cardano-node`` (``10.5.2``) tools through the same offline,
fail-closed pipeline as Waves 1-3:

* pinned offline Hackage sdists (``ghc-hackage-offline-tarballs``
  store dir, hashes pinned in ``nix/hackage-tarballs.nix``) are
  hash-verified and unpacked read-only; a verified source is built
  with the pinned native compiler for that variant
  (``stock`` = nixpkgs GHC 9.14.1, ``stock-stable-ghc`` = the pinned
  oracle) via ``ghc --make`` using the sdist's own ``.cabal``
  executable stanza, then exercised with a live sanity canary;
* when no offline sdist exists but a real nix-built store binary
  does, the newest store binary is selected deterministically and
  the same live canary runs against that hash-verified binary,
  recorded as ``prebuilt-store-binary``;
* when neither exists (current state for both Wave-4 tools: no
  sdist, no store ``bin/<exe>``), an honest
  ``MISSING_OFFLINE_SOURCE`` is recorded (never fabricated, never a
  Haskell reimplementation: any ``probe``/``kernel`` record is
  refused by validation).

``cardano-node`` additionally gates on the ``iohk-nix`` crypto
provenance (``INV-FFI-004``): the ``blst`` / ``secp256k1`` / VRF
``libsodium`` triple MUST come from ``input-output-hk/iohk-nix``
(``iohkNix.overlays.crypto``) — never stock-nixpkgs ``libsodium``
and never Homebrew ``/opt/homebrew`` / ``/usr/local`` prefixes. A
missing ``iohk-nix`` flake pin, a missing store triple member, a
stock-sodium linkage leak, or a refused-prefix link-env leak marks
the cardano variants ``BLOCKED_CRYPTO`` (fail closed); nothing
unverified ever reaches a compiler or linker.

``temurin-jar`` is recorded ``BLOCKED_JVM_COMPILER`` for both tools:
no JVM-hosted 9.14 compiler artifact exists in ``/nix/store``.

Only the standard library is used. Compilers, helpers, and
flagship binaries must resolve under ``/nix/store`` (``INV-FFI-004``);
anything else fails closed. This driver never spawns a Nix shell
evaluation: discovery is direct ``/nix/store`` resolution, so tests
running inside an active Nix shell can never trigger a nested Nix
evaluation. Children run argv-style with a
credential-stripped environment, in their own process session, with
whole-group ``SIGKILL`` plus reap on timeout. Build scratch lives in
a temporary directory outside the repository. No network use anywhere.
Hadrian is refused everywhere: any child argv mentioning ``hadrian``
raises ``ValueError`` before spawning (Cabal/``ghc --make`` stage
only; no meta-build system anywhere in this driver or any command it
records).

``--check`` runs everything live and writes
``docs/reports/flagship-wave4-real-receipt.json`` atomically
(temp file in the same directory + ``os.replace``; everything except
measured ``wall_seconds`` is byte-stable across reruns). Exit status:
0 no build/test failure and receipt valid (documented ``MISSING`` /
``BLOCKED_JVM_COMPILER`` gaps allowed; ``BLOCKED_COMPILER`` /
``BLOCKED_CRYPTO`` / corrupt sources fail), 1 build/canary failure,
corrupt source, missing pins, or invalid receipt, 2 usage or missing
offline toolchain.

``--host`` selects the machine the receipt describes: ``local``
(default) or ``x86_64-linux-9`` (alias ``linux-9``), the canonical
Hetzner NixOS builder (addressing lives in ``scripts/remote_ssh.py``;
run the builder leg via ``scripts/remote_ssh.sh x86_64-linux-9
python3 <repo>/scripts/run_flagship_wave4_real.py --check --host
x86_64-linux-9``). ``--check --host x86_64-linux-9`` on any other
kernel fails closed instead of mislabeling the run. ``--dry-run``
resolves toolchains/tarballs/pins and prints the execution plan as
JSON to stdout without building (a cross-host plan is allowed there;
the plan records whether it could execute here).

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

TOOL = "run_flagship_wave4_real.py"
TOOL_VERSION = "1.0"
SCHEMA = 1

ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(ROOT / "scripts"))

from compiler_variants import VARIANT_BY_KEY  # noqa: E402

DEFAULT_RECEIPT = ROOT / "docs" / "reports" / "flagship-wave4-real-receipt.json"
PINS_FILE = ROOT / "nix" / "hackage-tarballs.nix"
ORACLE_MANIFEST = ROOT / "artifacts" / "native-ghc" / "manifest.json"

#: Variants in scope for this Wave-4 slice (canonical keys from
#: ``scripts/compiler_variants.py``).
VARIANTS = ("stock", "stock-stable-ghc", "temurin-jar")

#: Tools in scope with the Wave-4-pinned upstream versions.
#: ``simplex-chat`` ``6.2.0`` matches the ecosystem closure pins;
#: ``cardano-node`` ``10.5.2`` matches the Wave-254 real-builds pin.
TOOLS = (
    {"name": "simplex-chat", "package": "simplex-chat",
     "version": "6.2.0",
     "tarball_glob": "simplex-chat-*.tar.gz",
     "store_exe_globs": ("/*simplex-chat*/bin/simplex-chat",),
     "exe": "simplex-chat"},
    {"name": "cardano-node", "package": "cardano-node",
     "version": "10.5.2",
     "tarball_glob": "cardano-node-*.tar.gz",
     "store_exe_globs": ("/*cardano-node*/bin/cardano-node",),
     "exe": "cardano-node"},
)

#: Host names accepted by ``--host``. ``local`` runs on this machine;
#: ``x86_64-linux-9`` (alias ``linux-9``) is the canonical Hetzner
#: NixOS builder (see ``scripts/remote_ssh.py`` ``LINUX_BUILDER_ALIAS``).
HOST_LOCAL = "local"
HOST_LINUX_9 = "x86_64-linux-9"
HOST_ALIASES = {"linux-9": HOST_LINUX_9}
KNOWN_HOSTS = (HOST_LOCAL, HOST_LINUX_9)

#: The one blessed crypto provenance schema for cardano-node.
CRYPTO_OVERLAY = "iohkNix.overlays.crypto"
IOHK_NIX_SOURCE = "input-output-hk/iohk-nix"

#: Cardano crypto triple (VRF fork spelling for libsodium is mandatory).
CRYPTO_LIBS = ("libsodium-vrf", "secp256k1", "blst")

#: Prefixes that must never provision a flagship tool or library.
REFUSED_PREFIXES = ("/opt/homebrew", "/usr/local", "/opt/local")

#: Link/include environment variables scanned for refused-prefix leaks.
LINK_ENV_VARS = ("LD_LIBRARY_PATH", "LIBRARY_PATH", "DYLD_LIBRARY_PATH",
                 "C_INCLUDE_PATH", "PKG_CONFIG_PATH")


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
                "on the builder via: scripts/remote_ssh.sh "
                "x86_64-linux-9 python3 "
                "<repo>/scripts/run_flagship_wave4_real.py --check "
                "--host x86_64-linux-9")
    return canonical


COMPILE_TIMEOUT = 600.0
SHORT_TIMEOUT = 120.0

#: Hadrian is not a build stage anywhere in this driver (Cabal /
#: ``ghc --make`` only). Any child argv naming it is refused before
#: spawning.
_HADRIAN_RE = re.compile(r"(^|/)(hadrian(\.exe)?|hadrian\.sh)$",
                         re.IGNORECASE)


def assert_hadrian_free(argv: list[str] | tuple[str, ...]) -> None:
    """Refuse Hadrian argv tokens (zero-Hadrian invariant)."""
    for token in argv:
        base = str(token).split("\\")[-1]
        if _HADRIAN_RE.search(base) or base == "hadrian":
            raise ValueError(
                f"refused Hadrian invocation: {token!r} "
                "(Cabal/ghc --make stage only)")


def _make_jobs() -> int:
    """Bounded parallel jobs for upstream suite/make runs."""
    try:
        n = os.cpu_count() or 4
    except NotImplementedError:
        n = 4
    return max(1, min(16, n))


#: Nix base32 alphabet (RFC-draft ``nixbase32``), used by fixed-output
#: derivations in ``nix/hackage-tarballs.nix``.
_NIX_B32 = "0123456789abcdfghijklmnpqrsvwxyz"

#: Substrings (upper-cased) that disqualify an env var from reaching a
#: compiler or generated-program child.
_SECRET_ENV_SUBSTRINGS = ("TOKEN", "SECRET", "CREDENTIAL", "PASSWORD",
                          "PRIVATE", "KEY", "AUTH")

_SECRET_ENV_RE = re.compile("|".join(_SECRET_ENV_SUBSTRINGS))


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

    Hadrian argv is refused before spawning (zero-Hadrian invariant).
    """
    assert_hadrian_free(argv)
    env = _sanitized_env(extra_env)
    start = time.monotonic()
    proc = subprocess.Popen(
        [str(a) for a in argv],
        stdin=subprocess.PIPE if stdin_text is not None else None,
        stdout=subprocess.PIPE, stderr=subprocess.PIPE,
        cwd=str(cwd), env=env, start_new_session=True)
    try:
        out, err = proc.communicate(
            input=stdin_text.encode("utf-8") if stdin_text is not None
            else None, timeout=timeout)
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
        for stream in (proc.stdout, proc.stderr, proc.stdin):
            try:
                if stream is not None:
                    stream.close()
            except (OSError, ValueError):
                pass
        wall = time.monotonic() - start
        return {"command": [str(a) for a in argv],
                "exit_code": None,
                "stdout": "", "stderr": "timeout-expired",
                "wall_seconds": round(wall, 3), "timed_out": True}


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
    text = Path(pins_file).read_text(encoding="utf-8")
    pins: dict[str, dict[str, str]] = {}
    for name, url, digest in _PINS_RE.findall(text):
        pins[name] = {"url": url, "nix_sha256": digest,
                      "sha256": _nix_b32_decode(digest).hex()}
    return pins


def _load_pins() -> tuple[dict[str, dict[str, str]], str | None]:
    """Load pins tolerantly (sparse checkouts may lack ``nix/``)."""
    if not PINS_FILE.is_file():
        return {}, ("pins file absent: nix/hackage-tarballs.nix not in "
                    "this checkout; sources stay honestly unverifiable")
    try:
        return _parse_pins(PINS_FILE), None
    except (OSError, ValueError) as exc:
        return {}, f"pin parse failed: {exc}"


def _refuse_unless_store(path: str, *, what: str) -> Path:
    """Fail closed unless ``path`` resolves under the Nix store root.

    ``INV-FFI-004``: Homebrew (``/opt/homebrew``), ``/usr/local``,
    ``/opt/local``, and every other non-store toolchain is refused,
    never used. The root honors ``NIX_STORE_DIR`` so ``x86_64-linux-9``
    discovery never depends on a hardcoded macOS path.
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
    """
    if override:
        ghc = _refuse_unless_store(override, what=f"{role} compiler")
    elif role == "stock-stable-ghc":
        manifest = json.loads(ORACLE_MANIFEST.read_text(encoding="utf-8"))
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

    Parsed from the sdist's own ``.cabal`` file so a ``ghc --make``
    build honors the upstream stanza without hardcoding per-tool
    knowledge. Unknown languages fail closed (no silent default).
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


def _build_exe_from_sdist(src: Path, ghc: Path, out_bin: Path) -> dict:
    """Compile an upstream executable with ``ghc --make`` (Cabal stage).

    Entry point and language come from the sdist's own ``.cabal``
    executable stanza (see ``_cabal_exe_info``); the build is a single
    ``ghc --make`` invocation over shipped sources, so a missing
    dependency closure fails closed with the real GHC diagnostic
    instead of a guessed flag set. Never Hadrian.
    """
    cabal_name, main_is, lang_flag = _cabal_exe_info(src)
    argv = [str(ghc), "--make", "-O1", "-rtsopts", f"-i{src}",
            lang_flag, str(src / main_is), "-o", str(out_bin)]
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
    return [f"refused non-store linkage (INV-FFI-004): {lib}"
            for lib in libs
            if any(p in lib for p in REFUSED_PREFIXES)]


def _check_no_stock_sodium(libs: list[str]) -> list[str]:
    """Refuse stock-nixpkgs libsodium linkage for cardano (``INV-FFI-004``).

    Any linked ``libsodium`` that is not the iohk-nix VRF fork
    (``libsodium-vrf``) is the stock-nixpkgs leak: refused, never used
    as a cardano crypto provider.
    """
    problems: list[str] = []
    for lib in libs:
        if "libsodium" in lib.lower() and "vrf" not in lib.lower():
            problems.append(
                "refused stock-nixpkgs-libsodium linkage "
                f"(INV-FFI-004): {lib}")
    return problems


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
    """Version key parsed from a store path tail (``name-<ver>/...``).

    Each token normalizes to a ``(rank, value)`` pair (other text
    rank 0, digits rank 1) so mixed numeric/word tails still sort
    deterministically instead of raising ``TypeError`` on ``<`` --
    and a real numeric version always outranks an unversioned tail.
    """
    tail = path.rsplit("/bin/", 1)[0].rsplit("-", 1)[-1]
    parts: list = []
    for tok in re.split(r"[.+_~-]", tail):
        parts.append((1, int(tok)) if tok.isdigit() else (0, tok))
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


# ---------------------------------------------------------------------------
# INV-FFI-004 cardano crypto provenance (iohk-nix only; pure, offline)
# ---------------------------------------------------------------------------

def flake_pin_report() -> dict:
    """Parse ``flake.nix``/``flake.lock`` for the iohk-nix crypto pin."""
    flake_nix = ROOT / "flake.nix"
    flake_lock = ROOT / "flake.lock"
    nix_text = (flake_nix.read_text(encoding="utf-8")
                if flake_nix.is_file() else "")
    lock_text = (flake_lock.read_text(encoding="utf-8")
                 if flake_lock.is_file() else "")
    # Comment-only mentions (the wiring TODO in ``flake.nix``) are not a
    # pin: strip full-line ``#`` comments before matching.
    nix_code = "\n".join(
        line for line in nix_text.splitlines()
        if not line.lstrip().startswith("#"))
    has_input = re.search(r"(^|\s)iohk-nix\s*=", nix_code) is not None
    has_url = IOHK_NIX_SOURCE in nix_code
    lock_has_node = False
    lock_rev: str | None = None
    if lock_text:
        try:
            lock_doc = json.loads(lock_text)
            nodes = lock_doc.get("nodes", {})
            if "iohk-nix" in nodes or "iohk_nix" in nodes:
                lock_has_node = True
                node = nodes.get("iohk-nix", nodes.get("iohk_nix", {}))
                locked = node.get("locked", {}) if isinstance(node, dict) else {}
                lock_rev = locked.get("rev")
        except (ValueError, AttributeError):
            lock_has_node = "iohk-nix" in lock_text
    overlay_wired = CRYPTO_OVERLAY in nix_code
    return {
        "flake_nix_has_iohk_nix_input": has_input,
        "flake_nix_has_iohk_url": has_url,
        "flake_lock_has_iohk_nix_node": lock_has_node,
        "flake_lock_rev": lock_rev,
        "overlay_wired": overlay_wired,
        "pinned": bool(has_input and has_url and lock_has_node
                       and overlay_wired),
    }


def realized_crypto_paths() -> dict[str, list[str]]:
    """Realized ``/nix/store`` paths per crypto lib (hash-agnostic globs)."""
    realized: dict[str, list[str]] = {}
    for lib in CRYPTO_LIBS:
        realized[lib] = sorted(
            p for p in _store_glob(f"/nix/store/*{lib}*")
            if not p.endswith(".drv") and Path(p).exists())
    return realized


def stock_nixpkgs_libsodium_paths() -> list[str]:
    """Realized stock-nixpkgs ``libsodium`` store paths (never cardano).

    The iohk-nix VRF fork (``libsodium-vrf``) is excluded: only the stock
    ``nixpkgs`` spelling counts. Presence here is recorded, never used as
    a cardano provider.
    """
    return sorted(
        p for p in _store_glob("/nix/store/*-libsodium-[0-9]*")
        if "vrf" not in p and not p.endswith(".drv"))


def crypto_provenance_ok(report: dict) -> tuple[bool, str]:
    """``True`` only when the iohk-nix crypto triple backs cardano.

    Fails closed when any of ``blst`` / ``secp256k1`` /
    ``libsodium-vrf`` has no realized store path, when the overlay
    schema is not ``iohkNix.overlays.crypto``, or when the
    stock-nixpkgs-libsodium refusal flag is absent. Stock nixpkgs
    ``libsodium`` is NEVER an acceptable cardano provider.
    """
    realized = (report or {}).get("realized_store_paths", {})
    missing = [lib for lib in CRYPTO_LIBS if not realized.get(lib)]
    if missing:
        return False, ("cardano crypto missing iohk-nix store paths: "
                       + ", ".join(missing)
                       + " (never stock nixpkgs libsodium)")
    if CRYPTO_OVERLAY not in str((report or {}).get("overlay", "")):
        return False, (f"cardano crypto overlay is not {CRYPTO_OVERLAY} "
                        "(stock nixpkgs libsodium refused)")
    if not (report or {}).get("refuses_stock_nixpkgs_libsodium_for_cardano"):
        return False, "stock-nixpkgs-libsodium refusal flag absent"
    return True, ("cardano crypto via iohkNix.overlays.crypto "
                  "(blst/secp256k1/libsodium-vrf; "
                  "stock nixpkgs libsodium refused)")


def check_link_env_clean() -> list[str]:
    """Refuse Homebrew / ``/usr/local`` / ``/opt/local`` leakage via env."""
    problems: list[str] = []
    for var in LINK_ENV_VARS:
        value = os.environ.get(var, "")
        for prefix in REFUSED_PREFIXES:
            if prefix in value:
                problems.append(f"${var} references refused {prefix}")
    return problems


def check_crypto_gate() -> tuple[dict, list[str]]:
    """Run the full cardano crypto gate; return ``(report, problems)``."""
    problems: list[str] = []
    pin = flake_pin_report()
    if not pin["pinned"]:
        if not pin["flake_nix_has_iohk_nix_input"]:
            problems.append("flake.nix lacks iohk-nix input")
        if not pin["flake_nix_has_iohk_url"]:
            problems.append(f"flake.nix lacks {IOHK_NIX_SOURCE} url")
        if not pin["flake_lock_has_iohk_nix_node"]:
            problems.append("flake.lock lacks iohk-nix node")
        if not pin["overlay_wired"]:
            problems.append(f"flake.nix lacks {CRYPTO_OVERLAY} wiring")
    realized = realized_crypto_paths()
    for lib in CRYPTO_LIBS:
        if not realized[lib]:
            problems.append(f"no realized /nix/store path for {lib}")
    provenance = {
        "overlay": CRYPTO_OVERLAY,
        "iohk_nix_source": IOHK_NIX_SOURCE,
        "refuses_stock_nixpkgs_libsodium_for_cardano": True,
        "refused_prefixes": list(REFUSED_PREFIXES),
        "realized_store_paths": realized,
        "stock_nixpkgs_libsodium_present_but_unused":
            stock_nixpkgs_libsodium_paths(),
    }
    ok, detail = crypto_provenance_ok(provenance)
    if not ok:
        problems.append(detail)
    link_problems = check_link_env_clean()
    problems.extend(link_problems)
    # Note [pin-gated crypto_ok]: a realized store triple alone proves
    # nothing about provenance. ``crypto_ok`` additionally requires
    # the ``iohk-nix`` flake pin (input + url + lock node + overlay
    # wiring) and a clean link environment; a missing pin fails the
    # gate closed even when store paths happen to exist.
    gated_ok = ok and pin["pinned"] and not link_problems
    if ok and not gated_ok:
        if not pin["pinned"]:
            detail = ("cardano crypto store triple present but "
                      "iohk-nix flake pin missing; provenance "
                      "unverifiable (fail closed)")
            problems.append(detail)
        else:
            detail = ("cardano crypto refused link-env leak: "
                      + "; ".join(link_problems))
            problems.append(detail)
    report = {
        "flake_pin": pin,
        "crypto_provenance": provenance,
        "crypto_detail": detail,
        "crypto_ok": gated_ok,
        "link_env_problems": link_problems,
    }
    return report, problems


def _version_case(name: str, expected: str, rec: dict) -> tuple[bool, str]:
    """One ``--version`` verdict: exit 0, names the tool, pins the version.

    The version string is recorded in full; a drift from the Wave-4 pin
    is a problem (fail closed), never a silent relabel.
    """
    version = (rec["stdout"] + rec["stderr"]).strip()
    ok = (rec["exit_code"] == 0 and not rec["timed_out"]
          and name.lower() in version.lower()
          and expected in version)
    if rec["exit_code"] != 0 or rec["timed_out"]:
        return False, version
    if name.lower() not in version.lower():
        return False, version
    if expected not in version:
        return False, version
    return True, version


def _help_case(rec: dict) -> tuple[bool, str]:
    """One ``--help`` verdict: exit 0 with non-empty usage text.

    Deliberately lenient on wording (upstream help text is not pinned);
    strict on liveness: the binary must run offline and say something.
    Network-reaching subcommands (``simplex-chat`` remote init,
    ``cardano-node run`` with a topology) are never invoked.
    """
    text = (rec["stdout"] + rec["stderr"]).strip()
    ok = (rec["exit_code"] == 0 and not rec["timed_out"]
          and len(text) > 0)
    return ok, text


def _check_simplex_chat(binary: Path, work: Path,
                        path: str) -> tuple[dict, list[str]]:
    """Run live sanity checks with a real ``simplex-chat`` binary.

    ``--version`` must exit 0, name ``simplex-chat``, and carry the
    Wave-4 pin (``6.2.0``); ``--help`` must exit 0 with usage text.
    No network, no database init: only these two offline-safe flags.
    """
    problems: list[str] = []
    work.mkdir(parents=True, exist_ok=True)
    ver = _run_child([str(binary), "--version"], cwd=work,
                     timeout=SHORT_TIMEOUT,
                     extra_env={"PATH": path})
    ok_version, version = _version_case("simplex-chat", "6.2.0", ver)
    if not ok_version:
        problems.append(f"unexpected --version: {version[:200]!r}")
    help_rec = _run_child([str(binary), "--help"], cwd=work,
                          timeout=SHORT_TIMEOUT,
                          extra_env={"PATH": path})
    ok_help, _help_text = _help_case(help_rec)
    if not ok_help:
        problems.append(
            "--help failed "
            f"(exit={help_rec['exit_code']} timed_out={help_rec['timed_out']})")
    libs, inspector = _system_libs(binary)
    problems.extend(_check_system_libs(libs))
    functional = {
        "binary": str(binary),
        "store_hash": _store_hash(binary),
        "binary_sha256": _sha256_file(binary),
        "version": version.splitlines()[0] if version else "",
        "expected_version": "6.2.0",
        "version_record": {k: ver[k] for k in
                           ("command", "exit_code", "wall_seconds")},
        "help_record": {k: help_rec[k] for k in
                        ("command", "exit_code", "wall_seconds",
                         "timed_out")},
        "system_libs": libs, "system_libs_inspector": inspector,
        "passed": (1 if ok_version else 0) + (1 if ok_help else 0),
        "failed": (0 if ok_version else 1) + (0 if ok_help else 1),
        "total": 2,
        "cases": [
            {"name": "--version", "pass": ok_version,
             "exit_code": ver["exit_code"]},
            {"name": "--help", "pass": ok_help,
             "exit_code": help_rec["exit_code"]},
        ],
    }
    return functional, problems


def _check_cardano_node(binary: Path, work: Path, path: str,
                        crypto_ok: bool,
                        crypto_detail: str) -> tuple[dict, list[str]]:
    """Run live sanity checks with a real ``cardano-node`` binary.

    ``--version`` must exit 0, name ``cardano-node``, and carry the
    Wave-4 pin (``10.5.2``); ``--help`` must exit 0 with usage text;
    the ``crypto-provenance`` case passes only when the iohk-nix gate
    holds (``blst``/``secp256k1``/``libsodium-vrf``,
    ``iohkNix.overlays.crypto``; stock nixpkgs ``libsodium`` refused).
    ``cardano-node run`` is deliberately NOT used: it needs a topology
    and a database and is not an offline canary. Linked-library
    inspection additionally refuses stock-sodium linkage.
    """
    problems: list[str] = []
    work.mkdir(parents=True, exist_ok=True)
    ver = _run_child([str(binary), "--version"], cwd=work,
                     timeout=SHORT_TIMEOUT,
                     extra_env={"PATH": path})
    ok_version, version = _version_case("cardano-node", "10.5.2", ver)
    if not ok_version:
        problems.append(f"unexpected --version: {version[:200]!r}")
    help_rec = _run_child([str(binary), "--help"], cwd=work,
                          timeout=SHORT_TIMEOUT,
                          extra_env={"PATH": path})
    ok_help, _help_text = _help_case(help_rec)
    if not ok_help:
        problems.append(
            "--help failed "
            f"(exit={help_rec['exit_code']} timed_out={help_rec['timed_out']})")
    ok_crypto = crypto_ok
    if not ok_crypto:
        problems.append(f"crypto provenance refused: {crypto_detail}")
    libs, inspector = _system_libs(binary)
    problems.extend(_check_system_libs(libs))
    problems.extend(_check_no_stock_sodium(libs))
    functional = {
        "binary": str(binary),
        "store_hash": _store_hash(binary),
        "binary_sha256": _sha256_file(binary),
        "version": version.splitlines()[0] if version else "",
        "expected_version": "10.5.2",
        "version_record": {k: ver[k] for k in
                           ("command", "exit_code", "wall_seconds")},
        "help_record": {k: help_rec[k] for k in
                        ("command", "exit_code", "wall_seconds",
                         "timed_out")},
        "crypto_provenance": {"ok": ok_crypto, "detail": crypto_detail},
        "system_libs": libs, "system_libs_inspector": inspector,
        "passed": ((1 if ok_version else 0) + (1 if ok_help else 0)
                   + (1 if ok_crypto else 0)),
        "failed": ((0 if ok_version else 1) + (0 if ok_help else 1)
                   + (0 if ok_crypto else 1)),
        "total": 3,
        "cases": [
            {"name": "--version", "pass": ok_version,
             "exit_code": ver["exit_code"]},
            {"name": "--help", "pass": ok_help,
             "exit_code": help_rec["exit_code"]},
            {"name": "crypto-provenance", "pass": ok_crypto,
             "exit_code": None},
        ],
    }
    return functional, problems


#: Tool name -> canary runner. ``simplex-chat`` remote init and
#: ``cardano-node run`` stay out (network/database); the canaries
#: above are the whole functional surface.
CHECKERS = {"simplex-chat": _check_simplex_chat,
            "cardano-node": _check_cardano_node}

#: Upstream suite runners this script records (never reimplementations).
KNOWN_SUITE_RUNNERS = ("upstream-cabal-tests", "functional-check",
                       "unavailable")


def _describe_suite(top: Path, name: str) -> dict:
    """Describe the executable upstream suite inside an unpacked sdist.

    Wave-4 sdists are not in the offline store today, so this runs only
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
        cands = sorted(tarball_dir.glob(glob_pat))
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
    stem = (tb.name[: -len(".tar.gz")] if tb.name.endswith(".tar.gz")
            else tb.name)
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
                     variant: str, work: Path, path: str,
                     checker_args: dict | None = None) -> tuple[dict, list[str]]:
    """Build one tool with one variant compiler and run its canary."""
    problems: list[str] = []
    work.mkdir(parents=True, exist_ok=True)
    out_bin = work / f"{name}-{variant}"
    build = _build_exe_from_sdist(src, ghc, out_bin)
    record: dict = {
        "status": "BUILD_FAILED",
        "compiler": {"path": str(ghc), "version": ghc_version},
        "build": {k: build[k] for k in
                  ("command", "exit_code", "wall_seconds", "timed_out")},
        "build_stderr_tail": build["stderr"][-1000:],
        "binary": None, "functional": None, "note": "",
    }
    ok = (build["exit_code"] == 0 and not build["timed_out"]
          and out_bin.is_file())
    if not ok:
        problems.append(f"{name}/{variant}: build failed "
                        f"(exit={build['exit_code']})")
        record["note"] = (f"Real upstream {name} build failed with "
                          f"{variant} compiler.")
        return record, problems
    record["binary"] = {
        "sha256": _sha256_file(out_bin),
        "ephemeral_scratch": True,
    }
    checker = CHECKERS[name]
    if checker_args:
        functional, fproblems = checker(out_bin, work / "functional",
                                       path, **checker_args)
    else:
        functional, fproblems = checker(out_bin, work / "functional", path)
    problems.extend(f"{name}/{variant}: {p}" for p in fproblems)
    record["functional"] = functional
    record["status"] = "BUILT" if not fproblems else "BUILD_FAILED"
    record["note"] = (f"Real upstream {name} built from sdist with "
                      f"{variant} compiler; live canary ran end to end.")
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


def collect_status(*, tarball_dir: Path | None,
                   stock_ghc: str | None, oracle_ghc: str | None,
                   scratch: Path,
                   host: str = HOST_LOCAL,
                   pins: dict | None = None,
                   pins_problem: str | None = None) -> tuple[dict, list[str]]:
    """Verify Wave-4 sources, run live canaries, assemble the receipt."""
    host = _normalize_host(host)
    problems: list[str] = []
    if pins is None:
        pins, pins_problem = _load_pins()
    if pins_problem:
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
    compilers: dict[str, dict] = {}
    for role in ("stock", "stock-stable-ghc"):
        try:
            ghc, version = _resolve_compiler(
                role, stock_ghc if role == "stock" else oracle_ghc)
            compilers[role] = {"path": ghc, "version": version}
        except (SystemExit, OSError) as exc:
            # Note [missing-manifest tolerance]: the oracle manifest
            # (``artifacts/native-ghc/manifest.json``) is absent from
            # sparse checkouts; that is an honest ``BLOCKED_COMPILER``
            # problem, never an unhandled ``OSError`` crash.
            problems.append(f"{role}: {exc}")
    java = shutil.which("java")
    java_version = ""
    if java is not None:
        rec = _run_child([java, "-version"], cwd=ROOT,
                         timeout=SHORT_TIMEOUT)
        java_version = (rec["stdout"] + rec["stderr"]).strip().splitlines()
        java_version = java_version[0] if java_version else ""
    crypto_report, crypto_problems = check_crypto_gate()

    tools: dict[str, dict] = {}
    for spec in TOOLS:
        tname = spec["name"]
        entry: dict = {"name": tname, "package": spec["package"],
                       "version": spec["version"], "variants": {},
                       "tarball_glob": spec["tarball_glob"]}
        source, tb = _verify_tool_source(spec, tarball_dir, pins)
        entry["source"] = source
        if source.get("status") == "CORRUPT":
            problems.append(f"{tname}: {source.get('reason')}: "
                            f"{source.get('store_tarball')}")
        if tname == "cardano-node":
            entry["crypto"] = crypto_report
            problems.extend(f"cardano-node: {p}" for p in crypto_problems)
            crypto_ok = crypto_report["crypto_ok"]
            crypto_detail = crypto_report["crypto_detail"]
        else:
            crypto_ok, crypto_detail = True, "not-applicable (simplex-chat)"
        if source.get("status") == "VERIFIED" and tb is not None:
            entry["kind"] = "real-upstream-build"
            dest = scratch / f"src-{tname}"
            dest.mkdir(parents=True, exist_ok=True)
            try:
                top = _safe_unpack(tb, dest)
            except (ValueError, tarfile.TarError, OSError) as exc:
                entry["source"] = {
                    "status": "CORRUPT", "store_tarball": str(tb),
                    "reason": f"unpack refused (fail closed): {exc}"}
                problems.append(f"{tname}: {entry['source']['reason']}")
                entry["kind"] = "missing-offline-source"
                entry["functional"] = None
                entry["suite"] = {"runner": "unavailable",
                                  "reason": "source failed to unpack"}
                for variant in ("stock", "stock-stable-ghc"):
                    entry["variants"][variant] = {
                        "status": "MISSING_OFFLINE_SOURCE",
                        "reason": "source failed to unpack"}
                entry["variants"]["temurin-jar"] = _blocked_jvm(
                    java, java_version)
                tools[tname] = entry
                continue
            try:
                entry["exe_info"] = dict(
                    zip(("cabal_file", "main_is", "language_flag"),
                        _cabal_exe_info(top)))
            except SystemExit as exc:
                entry["exe_info"] = {"error": str(exc)}
            entry["suite"] = _describe_suite(top, tname)
            if entry["suite"]["runner"] not in KNOWN_SUITE_RUNNERS:
                problems.append(
                    f"{tname}: unknown suite runner "
                    f"{entry['suite']['runner']!r}")
            for variant in ("stock", "stock-stable-ghc"):
                if tname == "cardano-node" and not crypto_ok:
                    entry["variants"][variant] = {
                        "status": "BLOCKED_CRYPTO",
                        "reason": crypto_detail,
                        "compiler": ({"path": str(compilers[variant]["path"]),
                                      "version": compilers[variant]["version"]}
                                     if variant in compilers else None),
                        "note": "source verified but cardano crypto gate "
                                "failed; refusing to build/link without "
                                "iohk-nix blst/secp256k1/libsodium-vrf"}
                    problems.append(
                        f"{tname}/{variant}: BLOCKED_CRYPTO: {crypto_detail}")
                    continue
                if variant not in compilers:
                    entry["variants"][variant] = {
                        "status": "BLOCKED_COMPILER",
                        "reason": f"{variant} compiler unavailable"}
                    continue
                ghc = compilers[variant]["path"]
                kwargs: dict = {}
                if tname == "cardano-node":
                    kwargs = {"checker_args": {
                        "crypto_ok": crypto_ok,
                        "crypto_detail": crypto_detail}}
                record, sub = _build_and_check(
                    name=tname, src=top, ghc=ghc,
                    ghc_version=compilers[variant]["version"],
                    variant=variant, work=scratch / f"work-{tname}-{variant}",
                    path=path, **kwargs)
                problems.extend(sub)
                entry["variants"][variant] = record
        else:
            prebuilt, cands = _select_prebuilt(spec)
            entry["prebuilt_candidates"] = cands
            if prebuilt is None:
                entry["kind"] = "missing-offline-source"
                entry["functional"] = None
                entry["suite"] = {"runner": "unavailable",
                                  "reason": "no offline source and no "
                                            "nix-built binary realized"}
                for variant in ("stock", "stock-stable-ghc"):
                    if tname == "cardano-node" and (
                            crypto_problems or source.get("status")
                            == "CORRUPT"):
                        entry["variants"][variant] = {
                            "status": "BLOCKED_CRYPTO"
                            if crypto_problems else "MISSING_OFFLINE_SOURCE",
                            "reason": ("; ".join(crypto_problems)
                                       if crypto_problems
                                       else source.get("reason", ""))}
                    else:
                        entry["variants"][variant] = {
                            "status": "MISSING_OFFLINE_SOURCE",
                            "reason": source.get("reason", "")}
                if source.get("status") != "CORRUPT" and not (
                        tname == "cardano-node" and crypto_problems):
                    problems.append(
                        f"{tname}: no {spec['version']} binary in "
                        f"{_store_root()}")
            else:
                _refuse_unless_store(str(prebuilt), what=f"{tname} binary")
                entry["kind"] = "prebuilt-store-binary"
                checker = CHECKERS[tname]
                if tname == "cardano-node":
                    functional, fproblems = checker(
                        prebuilt, scratch / f"work-{tname}", path,
                        crypto_ok=crypto_report["crypto_ok"],
                        crypto_detail=crypto_report["crypto_detail"])
                else:
                    functional, fproblems = checker(
                        prebuilt, scratch / f"work-{tname}", path)
                problems.extend(fproblems)
                entry["functional"] = functional
                ok = functional["failed"] == 0 and not fproblems
                for variant in ("stock", "stock-stable-ghc"):
                    if tname == "cardano-node" and not crypto_ok:
                        status = "BLOCKED_CRYPTO"
                        note = ("canary ran for evidence; variants stay "
                                "blocked: " + crypto_detail)
                    else:
                        status = ("PREBUILT_VERIFIED"
                                  if ok else "PREBUILT_FAILED")
                        note = ("Same nix-built binary (hash-verified); "
                                "cannot rebuild per variant without "
                                "offline source. Functional checks ran "
                                "live.")
                    entry["variants"][variant] = {
                        "status": status,
                        "shared_binary": True,
                        "binary": str(prebuilt),
                        "binary_sha256": functional["binary_sha256"],
                        "note": note,
                        "functional_ref": True,
                    }
                    if status in ("PREBUILT_FAILED", "BLOCKED_CRYPTO"):
                        problems.append(
                            f"{tname}/{variant}: {status}: "
                            f"{note[:200]}")
        entry["variants"]["temurin-jar"] = _blocked_jvm(java, java_version)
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
        "crypto": crypto_report,
        "tools": tools,
        "timing_note": "wall_seconds are measured live, not byte-stable; "
                       "every other field is deterministic across reruns.",
        "overall": "pass" if not problems else "fail",
        "problems": sorted(set(problems)),
    }
    return doc, sorted(set(problems))


def validate_receipt(doc: dict) -> list[str]:
    """Fail-closed schema/contract checks over the assembled receipt."""
    problems: list[str] = []
    if not isinstance(doc, dict):
        return ["receipt is not an object"]
    if doc.get("schema") != SCHEMA:
        problems.append(f"schema drift: {doc.get('schema')!r}")
    if doc.get("tool") != TOOL:
        problems.append(f"tool drift: {doc.get('tool')!r}")
    if doc.get("tool_version") != TOOL_VERSION:
        problems.append(
            f"tool_version drift: {doc.get('tool_version')!r}")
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
    crypto = doc.get("crypto")
    if not isinstance(crypto, dict):
        problems.append("crypto gate report missing")
    else:
        prov = crypto.get("crypto_provenance", {})
        if not isinstance(prov, dict):
            problems.append("crypto provenance missing")
        elif not prov.get("refuses_stock_nixpkgs_libsodium_for_cardano"):
            problems.append("crypto refusal flag missing "
                            "(stock sodium must be refused)")
        if crypto.get("crypto_ok"):
            ok, _detail = crypto_provenance_ok(prov)
            if not ok:
                problems.append("crypto marked ok but provenance check fails")
    tools = doc.get("tools")
    if not isinstance(tools, dict):
        return problems + ["tools is not an object"]
    for spec in TOOLS:
        tname = spec["name"]
        entry = tools.get(tname)
        if not isinstance(entry, dict):
            problems.append(f"{tname}: entry missing")
            continue
        if entry.get("version") != spec["version"]:
            problems.append(f"{tname}: version drift: "
                            f"{entry.get('version')!r}")
        if "probe" in json.dumps(entry).lower():
            problems.append(f"{tname}: probe-kernel record forbidden")
        if "kernel" in json.dumps(entry).lower():
            problems.append(f"{tname}: probe-kernel record forbidden")
        if entry.get("kind") not in ("prebuilt-store-binary",
                                     "real-upstream-build",
                                     "missing-offline-source"):
            problems.append(f"{tname}: bad kind {entry.get('kind')!r}")
        suite = entry.get("suite")
        if isinstance(suite, dict):
            if suite.get("runner") not in KNOWN_SUITE_RUNNERS:
                problems.append(f"{tname}: bad suite runner "
                                f"{suite.get('runner')!r}")
            if suite.get("runner") == "unavailable" and not suite.get("reason"):
                problems.append(f"{tname}: unavailable suite without reason")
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
                            "BLOCKED_COMPILER", "BLOCKED_CRYPTO"):
                problems.append(f"{tname}/{variant}: {status}: "
                                f"{rec.get('reason', rec.get('note', ''))}")
            elif status in ("MISSING_OFFLINE_SOURCE",
                            "BLOCKED_JVM_COMPILER"):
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
            for key in ("binary", "binary_sha256"):
                val = rec.get(key)
                if key == "binary" and isinstance(val, str):
                    prefix = str(_store_root()).rstrip("/") + "/"
                    if not val.startswith(prefix):
                        problems.append(
                            f"{tname}/{variant}: non-store binary refused "
                            f"(INV-FFI-004): {val}")
                if key == "binary_sha256" and val is not None and not re.fullmatch(
                        r"[0-9a-f]{64}", val):
                    problems.append(
                        f"{tname}: malformed {key}")
            functional = rec.get("functional")
            if isinstance(functional, dict):
                for key in ("binary_sha256",):
                    val = functional.get(key)
                    if val is not None and not re.fullmatch(
                            r"[0-9a-f]{64}", val):
                        problems.append(
                            f"{tname}/{variant}: malformed {key}")
        functional = entry.get("functional")
        if isinstance(functional, dict):
            for key in ("binary_sha256",):
                val = functional.get(key)
                if val is not None and not re.fullmatch(
                        r"[0-9a-f]{64}", val):
                    problems.append(
                        f"{tname}: malformed {key}")
            cases = functional.get("cases", [])
            if not isinstance(cases, list) or not cases:
                problems.append(f"{tname}: functional cases missing")
            else:
                passed = sum(1 for c in cases if c.get("pass"))
                failed = sum(1 for c in cases if not c.get("pass"))
                if (functional.get("passed", -1) != passed
                        or functional.get("failed", -1) != failed
                        or functional.get("total", -1) != len(cases)):
                    problems.append(
                        f"{tname}: inconsistent functional counts")
                for case in cases:
                    if not case.get("pass"):
                        problems.append(
                            f"{tname}/{case.get('name')}: "
                            f"canary case failed")
            if tname == "cardano-node":
                prov = functional.get("crypto_provenance", {})
                if not isinstance(prov, dict) or "ok" not in prov:
                    problems.append(
                        f"{tname}: crypto provenance record missing")
                elif prov.get("ok") and not entry.get("crypto", {}).get(
                        "crypto_ok", False):
                    problems.append(
                        f"{tname}: canary claims crypto ok while gate "
                        "reports blocked")
        if entry.get("kind") == "real-upstream-build":
            src = entry.get("source", {})
            if src.get("status") != "VERIFIED":
                problems.append(f"{tname}: source not verified")
            elif not re.fullmatch(r"[0-9a-f]{64}",
                                   src.get("sha256", "")):
                problems.append(f"{tname}: source SHA-256 malformed")
        if tname == "cardano-node" and not entry.get("crypto"):
            problems.append(f"{tname}: crypto gate report missing")
    return problems


def dry_run_status(*, tarball_dir: Path | None,
                   stock_ghc: str | None, oracle_ghc: str | None,
                   host: str,
                   pins: dict | None = None,
                   pins_problem: str | None = None) -> tuple[dict, list[str]]:
    """Resolve toolchains/tarballs/pins; print the plan without building.

    No compiler is invoked beyond ``--version``, no tarball is
    unpacked for building, and nothing is written: the returned plan
    records per-tool source status (hash-verified or honestly
    missing), the prebuilt store binaries each canary would execute,
    the cardano crypto gate state, and whether the plan could execute
    on this machine (``can_execute_here`` with a remote command when
    it cannot).
    """
    host = _normalize_host(host)
    problems: list[str] = []
    if pins is None:
        pins, pins_problem = _load_pins()
    if pins_problem:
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
    prebuilt: dict[str, str] = {}
    cands_map: dict[str, list[str]] = {}
    for spec in TOOLS:
        binary, cands = _select_prebuilt(spec)
        prebuilt[spec["name"]] = str(binary) if binary else ""
        cands_map[spec["name"]] = cands
    crypto_report, crypto_problems = check_crypto_gate()
    sources: dict[str, dict] = {}
    if tarball_dir is not None and tarball_dir.is_dir():
        for spec in TOOLS:
            glob_pat = spec["tarball_glob"]
            matches = sorted(p for p in tarball_dir.glob(glob_pat)
                             if p.is_file())
            tb = matches[-1] if matches else None
            if tb is None:
                sources[spec["name"]] = {
                    "status": "MISSING_OFFLINE_SOURCE",
                    "reason": "no sdist offline; prebuilt store binary "
                              "canary only",
                    "prebuilt_binary": prebuilt[spec["name"]] or None,
                }
                continue
            stem = (tb.name[: -len(".tar.gz")]
                    if tb.name.endswith(".tar.gz") else tb.name)
            pin = pins.get(stem)
            if not pins:
                sources[spec["name"]] = {
                    "status": "MISSING_OFFLINE_SOURCE",
                    "reason": "pins unavailable; refusing to build "
                              "unverified source (fail closed)",
                    "store_tarball": str(tb),
                    "prebuilt_binary": prebuilt[spec["name"]] or None}
                continue
            if pin is None:
                sources[spec["name"]] = {
                    "status": "CORRUPT",
                    "reason": f"no pin for {stem}",
                    "prebuilt_binary": prebuilt[spec["name"]] or None}
                continue
            digest = _sha256_file(tb)
            if digest != pin["sha256"]:
                sources[spec["name"]] = {
                    "status": "CORRUPT",
                    "reason": "digest mismatch; refused (fail closed)"}
                problems.append(
                    f"{spec['name']}: SHA-256 mismatch for {tb.name}")
                continue
            sources[spec["name"]] = {
                "status": "VERIFIED", "sha256": digest,
                "store_tarball": str(tb)}
    can_execute = (host == HOST_LOCAL or
                   (sys.platform.startswith("linux")
                    and platform.machine() == "x86_64"
                    and host == HOST_LINUX_9))
    plan = {
        "tool": TOOL,
        "mode": "dry-run",
        "compat": _compat_profile(),
        "build_system": "Cabal/ghc --make stage only (meta-build-free)",
        "linux_builder": HOST_LINUX_9,
        "inv": "INV-FFI-004",
        "host": {
            "name": host,
            "platform": sys.platform,
            "machine": platform.machine(),
            "store_dir": str(_store_root()),
            "can_execute_here": can_execute,
            "remote_command": (
                None if can_execute else
                "scripts/remote_ssh.sh x86_64-linux-9 python3 "
                "<repo>/scripts/run_flagship_wave4_real.py --check "
                "--host x86_64-linux-9"),
        },
        "compilers": compilers,
        "tool_bins": tool_bins,
        "tarball_dir": str(tarball_dir) if tarball_dir else None,
        "sources": sources,
        "prebuilt_binaries": prebuilt,
        "prebuilt_candidates": cands_map,
        "crypto": crypto_report,
        "crypto_problems": crypto_problems,
        "notes": ("no builds ran; sources hash-verified only; "
                  "nothing written; never spawns a Nix shell evaluation, "
                  "so no nested Nix evaluation inside an active Nix shell"),
    }
    return plan, sorted(set(problems))


def _atomic_write_json(receipt: Path, doc: dict) -> bytes:
    """Write the receipt atomically (temp file + ``os.replace``)."""
    blob = (json.dumps(doc, indent=2, sort_keys=True) + "\n").encode("utf-8")
    receipt.parent.mkdir(parents=True, exist_ok=True)
    fd, tmp_name = tempfile.mkstemp(prefix=receipt.name + ".",
                                     dir=str(receipt.parent))
    try:
        with os.fdopen(fd, "wb") as fh:
            fh.write(blob)
        os.replace(tmp_name, receipt)
    except BaseException:
        try:
            os.unlink(tmp_name)
        except OSError:
            pass
        raise
    return blob


def main(argv: list[str] | None = None) -> int:
    """CLI: ``--check`` runs live and writes the receipt (default path)."""
    ap = argparse.ArgumentParser(
        description="Flagships Wave 4 real-build + sanity-canary "
                    "driver (simplex-chat, cardano-node).")
    ap.add_argument("--check", action="store_true",
                    help="run live canaries/builds and write the receipt")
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
            prefix="flagship-wave4-real-") as tmp:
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
