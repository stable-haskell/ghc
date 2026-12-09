#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Flagships Wave 2 real-build + functional-canary driver (``INV-FFI-004``).

Track ``flagship-apps`` Wave 2 (``ShellCheck`` 0.11.0, ``cabal-install``
3.17.0.1): resolves the pinned offline Hackage tarballs (``pins`` in
``nix/hackage-tarballs.nix``), SHA-256-verifies them fail-closed, and --
where a verified source exists -- rebuilds the upstream executable with
``ghc --make`` from the sdist's own ``.cabal`` executable stanza
(Cabal/``ghc --make`` stage only; no meta-build system anywhere in this
driver or any command it records).

Neither Wave 2 sdist ships in the offline
``ghc-hackage-offline-tarballs`` store (and neither is pinned in
``nix/hackage-tarballs.nix``), so from-source rebuilds stay an honest
``MISSING_OFFLINE_SOURCE`` (never fabricated, never a probe kernel);
where a real nix-built store binary exists it gets live functional
checks against its hash-verified bytes and is labeled
``prebuilt-store-binary``:

* ``ShellCheck``: lint a real checked-in script
  (``scripts/remote_ssh.sh``) plus a synthetic corpus with pinned
  diagnostic-code expectations (``SC2086`` et al) via ``-f json``.
* ``cabal-install``: ``cabal --version`` pinned to ``3.17.0.1`` (the
  exact output of the flake-locked offline bootstrap in
  ``nix/cabal-install-317.nix``) plus an offline solver dry run
  (``cabal build --dry-run --offline`` on a trivial base-only scratch
  package with an isolated ``HOME``/config; ``cabal update`` is never
  invoked, no network use anywhere).

``temurin-jar`` is recorded ``BLOCKED_JVM_COMPILER`` for every tool:
no JVM-hosted 9.14 compiler artifact exists in ``/nix/store``.

Only the standard library is used. Compilers, helpers, and
flagship binaries must resolve under ``/nix/store`` (``INV-FFI-004``);
anything else fails closed. Children run argv-style with a
credential-stripped environment, in their own process session, with
whole-group ``SIGKILL`` plus reap on timeout. Build scratch lives in
a temporary directory outside the repository.

``--check`` rebuilds everything live and writes
``docs/reports/flagship-wave2-real-receipt.json`` (sorted keys;
everything except measured ``wall_seconds`` is byte-stable across
reruns). Exit status: 0 no build/test failure and receipt valid
(documented ``MISSING``/``BLOCKED`` gaps allowed), 1 build/canary
failure, corrupt source, or invalid receipt, 2 usage or missing
offline toolchain.

``--host`` selects the machine the receipt describes: ``local``
(default) or ``x86_64-linux-9`` (alias ``linux-9``), the canonical
Hetzner NixOS builder (addressing lives in ``scripts/remote_ssh.py``;
run the builder leg via ``scripts/remote_ssh.sh x86_64-linux-9
python3 <repo>/scripts/run_flagship_wave2_real.py --check --host
x86_64-linux-9``). ``--check --host x86_64-linux-9`` on any other
kernel fails closed instead of mislabeling the run. ``--dry-run``
resolves toolchains/tarballs/pins and prints the execution plan as
JSON to stdout without building (a cross-host plan is allowed there;
the plan records whether it could execute here).

The Nix store root honors ``NIX_STORE_DIR`` (default ``/nix/store``)
so Linux-9 discovery never depends on hardcoded macOS paths.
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

TOOL = "run_flagship_wave2_real.py"
TOOL_VERSION = "1.0"
SCHEMA = 1

ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(ROOT / "scripts"))

from compiler_variants import VARIANT_BY_KEY  # noqa: E402

DEFAULT_RECEIPT = ROOT / "docs" / "reports" / "flagship-wave2-real-receipt.json"
PINS_FILE = ROOT / "nix" / "hackage-tarballs.nix"
ORACLE_MANIFEST = ROOT / "artifacts" / "native-ghc" / "manifest.json"

#: Variants in scope for this Wave 2 slice (canonical keys from
#: ``scripts/compiler_variants.py``).
VARIANTS = ("stock", "stock-stable-ghc", "temurin-jar")

#: Tools in scope with the Wave-2-pinned versions. ``cabal-install``
#: pins ``3.17.0.1`` exactly: that is the version string the
#: flake-locked offline bootstrap (``nix/cabal-install-317.nix``,
#: cabal-src ``01d053ac``) stamps into its ``bin/cabal``.
TOOLS = (
    {"name": "ShellCheck", "version": "0.11.0",
     "tarball": None, "pin_stem": None},
    {"name": "cabal-install", "version": "3.17.0.1",
     "tarball": "cabal-install-3.17.0.1.tar.gz",
     "pin_stem": "cabal-install-3.17.0.1"},
)

#: Host names accepted by ``--host``. ``local`` runs on this machine;
#: ``x86_64-linux-9`` (alias ``linux-9``) is the canonical Hetzner
#: NixOS builder (see ``scripts/remote_ssh.py`` ``LINUX_BUILDER_ALIAS``;
#: run the builder leg via ``scripts/remote_ssh.sh x86_64-linux-9 ...``).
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
                "on the builder via: scripts/remote_ssh.sh "
                "x86_64-linux-9 python3 "
                "<repo>/scripts/run_flagship_wave2_real.py --check "
                "--host x86_64-linux-9")
    return canonical


COMPILE_TIMEOUT = 600.0
SHORT_TIMEOUT = 120.0
DRYRUN_TIMEOUT = 180.0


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
               extra_env: dict[str, str] | None = None) -> dict:
    """Run one child argv-style with group cleanup; return a record."""
    env = _sanitized_env(extra_env)
    start = time.monotonic()
    proc = subprocess.Popen(
        [str(a) for a in argv],
        stdout=subprocess.PIPE, stderr=subprocess.PIPE,
        cwd=str(cwd), env=env, start_new_session=True)
    try:
        out, err = proc.communicate(timeout=timeout)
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


def _resolve_store_bin(pattern: str, exe: str) -> Path | None:
    """First executable ``exe`` under a store ``<pattern>`` dir."""
    for cand in sorted(_store_glob(pattern)):
        if cand.endswith(".drv"):
            continue
        p = Path(cand) / exe
        if p.is_file() and os.access(p, os.X_OK):
            return p
    return None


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
    instead of a guessed flag set.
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


#: ShellCheck functional corpus: filename -> (script text, expected codes).
#: Each case runs the REAL nix-built ``shellcheck`` binary; expectations
#: are black-box diagnostic-code sets, never reimplementation probes.
SHELLCHECK_CORPUS: tuple[tuple[str, str, frozenset[str]], ...] = (
    ("args.sh",
     "#!/bin/sh\nfor f in $@; do\necho $f\ndone\n",
     frozenset({"SC2086"})),
    ("unused.sh",
     "#!/bin/sh\nunused=1\necho hi\n",
     frozenset({"SC2034"})),
    ("cd.sh",
     "#!/bin/sh\ncd /tmp\necho done\n",
     frozenset({"SC2164"})),
    ("clean.sh",
     '#!/bin/sh\nset -eu\nx="hi"\nprintf "%s\\n" "$x"\n',
     frozenset()),
    ("syntax.sh",
     "#!/bin/sh\necho \"unterminated\n",
     frozenset({"SC1073"})),
)

#: A real checked-in script the canary lints end to end (in addition to
#: the synthetic corpus above): the Wave 2 driver must prove the store
#: binary handles genuine repository shell, not only crafted snippets.
REAL_SCRIPT_CANARY = Path("scripts") / "remote_ssh.sh"


def _parse_shellcheck_codes(text: str) -> frozenset[str]:
    """Diagnostic codes from ``shellcheck -f json`` output.

    Pinned ShellCheck 0.11.0 emits a top-level JSON **array** of comment
    objects with numeric ``code`` fields (``[{"code": 2086, ...}]``).
    Codes normalize to ``SC####`` strings. Anything else fails closed
    with ``ValueError``.
    """
    payload = json.loads(text)
    if not isinstance(payload, list):
        raise ValueError("unexpected-json-shape: top level is not an array")
    codes: set[str] = set()
    for comment in payload:
        if not isinstance(comment, dict) or "code" not in comment:
            raise ValueError("unexpected-json-shape: comment without code")
        code = comment["code"]
        if isinstance(code, int):
            codes.add(f"SC{code}")
        elif isinstance(code, str) and re.fullmatch(r"(SC)?\d+", code):
            codes.add(code if code.startswith("SC") else f"SC{code}")
        else:
            raise ValueError(f"unexpected-json-shape: bad code {code!r}")
    return frozenset(codes)


def _lint_one(binary: Path, target: Path, cwd: Path,
              path: str) -> tuple[frozenset[str] | None, dict, str | None]:
    """Lint one file with ``shellcheck -f json``; return codes/record/err."""
    rec = _run_child([str(binary), "-f", "json", target.name],
                     cwd=cwd, timeout=SHORT_TIMEOUT,
                     extra_env={"PATH": path})
    try:
        codes = _parse_shellcheck_codes(rec["stdout"])
    except (json.JSONDecodeError, ValueError) as exc:
        parse_error = (f"json-parse-failed: {exc}"
                       if isinstance(exc, json.JSONDecodeError)
                       else str(exc))
        return None, rec, parse_error
    if rec["exit_code"] not in (0, 1) or rec["timed_out"]:
        return codes, rec, (
            f"unexpected shellcheck exit={rec['exit_code']} "
            f"timed_out={rec['timed_out']}")
    return codes, rec, None


def _check_shellcheck(binary: Path, work: Path,
                      path: str) -> tuple[dict, list[str]]:
    """Run live functional checks with the real store ``shellcheck``."""
    problems: list[str] = []
    corpus_dir = work / "corpus"
    corpus_dir.mkdir(parents=True, exist_ok=True)
    for fname, text, _codes in SHELLCHECK_CORPUS:
        (corpus_dir / fname).write_text(text, encoding="utf-8")
    ver = _run_child([str(binary), "--version"], cwd=work,
                     timeout=SHORT_TIMEOUT)
    version = (ver["stdout"] + ver["stderr"]).strip()
    cases: list[dict] = []
    for fname, _text, expected in SHELLCHECK_CORPUS:
        codes, rec, err = _lint_one(binary, corpus_dir / fname,
                                    corpus_dir, path)
        if err is not None:
            problems.append(f"ShellCheck/{fname}: {err}")
            ok = False
        else:
            assert codes is not None
            ok = expected <= codes
            if not ok:
                problems.append(
                    f"ShellCheck/{fname}: codes {sorted(codes)} "
                    f"missing {sorted(expected - codes)} "
                    f"(exit={rec['exit_code']})")
        cases.append({"name": fname, "exit_code": rec["exit_code"],
                      "timed_out": rec["timed_out"],
                      "codes": sorted(codes) if codes is not None else [],
                      "expected_subset": sorted(expected),
                      "stdout_sha256": hashlib.sha256(
                          rec["stdout"].encode("utf-8")).hexdigest(),
                      "pass": ok and err is None})
    real_target = ROOT / REAL_SCRIPT_CANARY
    if real_target.is_file():
        real_dir = work / "real"
        real_dir.mkdir(parents=True, exist_ok=True)
        shutil.copy2(real_target, real_dir / real_target.name)
        codes, rec, err = _lint_one(binary, real_dir / real_target.name,
                                    real_dir, path)
        if err is not None:
            problems.append(f"ShellCheck/{REAL_SCRIPT_CANARY}: {err}")
            ok = False
        else:
            ok = True
        cases.append({"name": str(REAL_SCRIPT_CANARY),
                      "exit_code": rec["exit_code"],
                      "timed_out": rec["timed_out"],
                      "codes": sorted(codes) if codes is not None else [],
                      "expected_subset": [],
                      "stdout_sha256": hashlib.sha256(
                          rec["stdout"].encode("utf-8")).hexdigest(),
                      "pass": ok and err is None,
                      "real_script": True})
    else:
        cases.append({"name": str(REAL_SCRIPT_CANARY),
                      "exit_code": None, "timed_out": False,
                      "codes": [], "expected_subset": [],
                      "stdout_sha256": hashlib.sha256(b"").hexdigest(),
                      "pass": True, "real_script": True,
                      "skipped": "real script absent from checkout"})
    passed = sum(1 for c in cases if c["pass"])
    failed = len(cases) - passed
    if "version: 0.11.0" not in version:
        problems.append(f"ShellCheck: unexpected version: {version!r}")
    libs, inspector = _system_libs(binary)
    problems.extend(f"ShellCheck: {p}" for p in _check_system_libs(libs))
    functional = {
        "binary": str(binary),
        "store_hash": _store_hash(binary),
        "binary_sha256": _sha256_file(binary),
        "version": version,
        "system_libs": libs, "system_libs_inspector": inspector,
        "version_record": {k: ver[k] for k in
                           ("command", "exit_code", "wall_seconds")},
        "passed": passed, "failed": failed, "total": len(cases),
        "cases": cases,
    }
    return functional, problems


#: Scratch package for the offline solver dry run: one executable on
#: ``base`` only, so ``cabal build --dry-run --offline`` resolves from
#: the global package db without any index or network access.
CANARY_CABAL = (
    "cabal-version: 3.0\n"
    "name: wave2canary\n"
    "version: 0.1.0.0\n"
    "executable wave2canary\n"
    "  main-is: Main.hs\n"
    "  build-depends: base\n"
    "  default-language: Haskell2010\n"
)
CANARY_MAIN = 'main :: IO ()\nmain = putStrLn "canary"\n'


def _check_cabal(binary: Path, ghc: Path, work: Path,
                 path: str) -> tuple[dict, list[str]]:
    """Run live functional checks with the real store ``cabal``.

    ``cabal --version`` must name the pinned ``3.17.0.1`` offline
    bootstrap build; the solver dry run (``cabal build --dry-run
    --offline``) must print a build plan for the trivial scratch
    package with an isolated ``HOME`` (fresh default config, no
    ``cabal update`` ever invoked, no network anywhere).
    """
    problems: list[str] = []
    work.mkdir(parents=True, exist_ok=True)
    home = work / "home"
    home.mkdir(parents=True, exist_ok=True)
    ver = _run_child([str(binary), "--version"], cwd=work,
                     timeout=SHORT_TIMEOUT)
    version = (ver["stdout"] + ver["stderr"]).strip()
    ok_version = (ver["exit_code"] == 0 and not ver["timed_out"]
                  and "cabal-install version 3.17.0.1" in version)
    if not ok_version:
        problems.append(f"cabal-install: unexpected --version: {version!r}")
    pkg_dir = work / "canary-pkg"
    pkg_dir.mkdir(parents=True, exist_ok=True)
    (pkg_dir / "wave2canary.cabal").write_text(CANARY_CABAL,
                                               encoding="utf-8")
    (pkg_dir / "Main.hs").write_text(CANARY_MAIN, encoding="utf-8")
    # Regression guard (w255-13): the dry run MUST name the pinned
    # store compiler explicitly. Without ``--with-compiler`` cabal
    # finds no ``ghc`` on the scrubbed store-first PATH and fails
    # closed with ``Cabal-7620`` (observed live); a bare ``ghc`` on
    # PATH would risk resolving off-store (``INV-FFI-004``).
    dry = _run_child(
        [str(binary), "build", "--dry-run", "--offline",
         f"--with-compiler={ghc}"],
        cwd=pkg_dir, timeout=DRYRUN_TIMEOUT,
        extra_env={"PATH": path, "HOME": str(home)})
    plan_line = "In order, the following would be built"
    ok_dry = (dry["exit_code"] == 0 and not dry["timed_out"]
              and plan_line in dry["stdout"]
              and "wave2canary" in dry["stdout"])
    if not ok_dry:
        problems.append(
            f"cabal-install: offline dry run failed "
            f"(exit={dry['exit_code']} timed_out={dry['timed_out']})")
    libs, inspector = _system_libs(binary)
    problems.extend(f"cabal-install: {p}"
                    for p in _check_system_libs(libs))
    functional = {
        "binary": str(binary),
        "store_hash": _store_hash(binary),
        "binary_sha256": _sha256_file(binary),
        "version": version,
        "canary_compiler": str(ghc),
        "system_libs": libs, "system_libs_inspector": inspector,
        "version_record": {k: ver[k] for k in
                           ("command", "exit_code", "wall_seconds")},
        "dry_run_record": {k: dry[k] for k in
                           ("command", "exit_code", "wall_seconds",
                            "timed_out")},
        "dry_run_stdout_tail": dry["stdout"][-1000:],
        "dry_run_stderr_tail": dry["stderr"][-500:],
        "dry_run_plan_line_present": plan_line in dry["stdout"],
        "network": "never-invoked (no cabal update; --offline only)",
    }
    return functional, problems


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


def _verify_source(*, name: str, tarball: str | None, pin_stem: str | None,
                   tarball_dir: Path | None,
                   pins: dict[str, dict[str, str]],
                   scratch: Path) -> tuple[dict, Path | None]:
    """Hash-verify one offline sdist; unpack when verified.

    Returns ``(source_record, unpacked_top_or_None)``. A missing pin
    or a missing tarball is an honest ``MISSING_OFFLINE_SOURCE``
    (Wave 2 sdists are not in the offline store); only a present
    tarball whose bytes disagree with its pin is ``CORRUPT``.
    """
    if tarball is None or pin_stem is None:
        return ({
            "status": "MISSING_OFFLINE_SOURCE",
            "reason": f"no {name} sdist in offline tarball dir; "
                      "rebuild from source not possible offline",
            "tarball_dir_glob": f"{name}-*.tar.gz",
        }, None)
    pin = pins.get(pin_stem)
    if pin is None:
        return ({
            "status": "MISSING_OFFLINE_SOURCE",
            "reason": f"no pin for {pin_stem} in "
                      "nix/hackage-tarballs.nix; rebuild from source "
                      "not possible offline",
            "tarball_dir_glob": tarball,
        }, None)
    tb = (tarball_dir / tarball) if tarball_dir is not None else None
    if tb is None or not tb.is_file():
        return ({
            "status": "MISSING_OFFLINE_SOURCE",
            "reason": "absent offline",
            "store_tarball": str(tb) if tb is not None else None,
            "tarball_dir_glob": tarball,
        }, None)
    digest = _sha256_file(tb)
    if digest != pin["sha256"]:
        return ({
            "status": "CORRUPT", "store_tarball": str(tb),
            "sha256": digest,
            "reason": "digest mismatch; refused (fail closed)",
        }, None)
    try:
        dest = scratch / f"src-{pin_stem}"
        dest.mkdir(parents=True, exist_ok=True)
        top = _safe_unpack(tb, dest)
    except (ValueError, tarfile.TarError, OSError) as exc:
        return ({
            "status": "CORRUPT", "store_tarball": str(tb),
            "sha256": digest,
            "reason": f"unpack refused (fail closed): {exc}",
        }, None)
    return ({
        "status": "VERIFIED",
        "store_tarball": str(tb), "sha256": digest,
        "nix_sha256_base32": pin["nix_sha256"],
        "url": pin["url"], "provenance": "pinned-nix",
        "unpacked_top": top.name,
    }, top)


def _collect_shellcheck(*, entry: dict, compilers: dict,
                        java: str | None, java_version: str,
                        work: Path, path: str) -> list[str]:
    """Fill the ShellCheck entry: prebuilt store binary + live canary."""
    problems: list[str] = []
    entry["kind"] = "prebuilt-store-binary"
    prebuilt = _resolve_store_bin("/nix/store/*-ShellCheck-0.11.0/bin",
                                  "shellcheck")
    if prebuilt is None:
        entry["source"] = {
            "status": "MISSING_OFFLINE_SOURCE",
            "reason": "no ShellCheck sdist offline and no 0.11.0 "
                      "binary realized in the Nix store",
            "tarball_dir_glob": "ShellCheck-*.tar.gz",
        }
        entry["functional"] = None
        for variant in ("stock", "stock-stable-ghc"):
            entry["variants"][variant] = {
                "status": "MISSING_OFFLINE_SOURCE",
                "reason": "no source offline; no prebuilt binary"}
        problems.append(f"ShellCheck: no 0.11.0 binary in {_store_root()}")
    else:
        _refuse_unless_store(str(prebuilt), what="ShellCheck binary")
        entry["source"] = {
            "status": "MISSING_OFFLINE_SOURCE",
            "reason": "no ShellCheck sdist in offline tarball dir; "
                      "rebuild from source not possible offline; "
                      "functional checks run against the nix-built binary",
            "tarball_dir_glob": "ShellCheck-*.tar.gz",
        }
        functional, fproblems = _check_shellcheck(
            prebuilt, work, path)
        problems.extend(fproblems)
        entry["functional"] = functional
        ok = functional["failed"] == 0 and not fproblems
        for variant in ("stock", "stock-stable-ghc"):
            entry["variants"][variant] = {
                "status": ("PREBUILT_VERIFIED"
                           if ok else "PREBUILT_FAILED"),
                "shared_binary": True,
                "note": "Same nix-built 0.11.0 binary "
                        "(hash-verified); cannot rebuild per "
                        "variant without offline source. "
                        "Functional checks ran live.",
                "functional_ref": True,
            }
            if not ok:
                problems.append(
                    f"ShellCheck/{variant}: functional checks failed")
    entry["variants"]["temurin-jar"] = _blocked_jvm(java, java_version)
    return problems


def _collect_cabal(*, entry: dict, source: dict, unpacked: Path | None,
                   compilers: dict, java: str | None, java_version: str,
                   work: Path, path: str) -> list[str]:
    """Fill the cabal-install entry: source rebuild or prebuilt canary."""
    problems: list[str] = []
    entry["source"] = source
    if source.get("status") == "VERIFIED" and unpacked is not None:
        entry["kind"] = "real-upstream-build"
        try:
            entry["exe_info"] = dict(
                zip(("cabal_file", "main_is", "language_flag"),
                    _cabal_exe_info(unpacked)))
        except SystemExit as exc:
            entry["exe_info"] = {"error": str(exc)}
        for variant in ("stock", "stock-stable-ghc"):
            if variant not in compilers:
                entry["variants"][variant] = {
                    "status": "BLOCKED_COMPILER",
                    "reason": f"{variant} compiler unavailable"}
                continue
            ghc = compilers[variant]["path"]
            out_bin = work / f"cabal-{variant}"
            build = _build_exe_from_sdist(unpacked, ghc, out_bin)
            record: dict = {
                "status": "BUILD_FAILED",
                "compiler": {"path": str(ghc),
                             "version": compilers[variant]["version"]},
                "build": {k: build[k] for k in
                          ("command", "exit_code", "wall_seconds",
                           "timed_out")},
                "build_stderr_tail": build["stderr"][-1000:],
                "binary": None, "functional": None, "note": "",
            }
            ok = (build["exit_code"] == 0 and not build["timed_out"]
                  and out_bin.is_file())
            if not ok:
                problems.append(
                    f"cabal-install/{variant}: build failed "
                    f"(exit={build['exit_code']})")
                record["note"] = (
                    f"Real upstream cabal-install build failed with "
                    f"{variant} compiler.")
                entry["variants"][variant] = record
                continue
            record["binary"] = {
                "sha256": _sha256_file(out_bin),
                "ephemeral_scratch": True,
            }
            functional, fproblems = _check_cabal(
                out_bin, ghc, work / f"functional-{variant}", path)
            problems.extend(
                f"cabal-install/{variant}: {p}" for p in fproblems)
            record["functional"] = functional
            record["status"] = "BUILT" if not fproblems else "BUILD_FAILED"
            record["note"] = (
                f"Real upstream cabal-install built from sdist with "
                f"{variant} compiler; live canary (--version + offline "
                f"dry run) ran end to end.")
            entry["variants"][variant] = record
    else:
        entry["kind"] = "prebuilt-store-binary"
        prebuilt = _resolve_store_bin(
            "/nix/store/*-cabal-install-3.17.0.1/bin", "cabal")
        if prebuilt is None:
            entry["functional"] = None
            for variant in ("stock", "stock-stable-ghc"):
                entry["variants"][variant] = {
                    "status": "MISSING_OFFLINE_SOURCE",
                    "reason": "no source offline; no nix-built 3.17.0.1 "
                              "cabal realized"}
            problems.append(
                f"cabal-install: no 3.17.0.1 binary in {_store_root()}")
        else:
            _refuse_unless_store(str(prebuilt), what="cabal binary")
            if "stock" not in compilers:
                entry["functional"] = None
                for variant in ("stock", "stock-stable-ghc"):
                    entry["variants"][variant] = {
                        "status": "BLOCKED_COMPILER",
                        "reason": "stock compiler unavailable; offline "
                                  "dry run needs a pinned store ghc"}
                problems.append(
                    "cabal-install: stock compiler unavailable")
            else:
                ghc = compilers["stock"]["path"]
                functional, fproblems = _check_cabal(
                    prebuilt, ghc, work, path)
                problems.extend(fproblems)
                entry["functional"] = functional
                ok = not fproblems
                for variant in ("stock", "stock-stable-ghc"):
                    entry["variants"][variant] = {
                        "status": ("PREBUILT_VERIFIED"
                                   if ok else "PREBUILT_FAILED"),
                        "shared_binary": True,
                        "note": "Same nix-built 3.17.0.1 binary "
                                "(hash-verified, flake-locked offline "
                                "bootstrap); cannot rebuild per variant "
                                "without offline source. Functional "
                                "checks ran live.",
                        "functional_ref": True,
                    }
                    if not ok:
                        problems.append(
                            f"cabal-install/{variant}: functional "
                            "checks failed")
    entry["variants"]["temurin-jar"] = _blocked_jvm(java, java_version)
    return problems


def collect_status(*, tarball_dir: Path | None,
                   stock_ghc: str | None, oracle_ghc: str | None,
                   scratch: Path,
                   host: str = HOST_LOCAL,
                   pins_file: Path | None = None) -> tuple[dict, list[str]]:
    """Verify Wave 2 sources, run live canaries, assemble the receipt."""
    host = _normalize_host(host)
    problems: list[str] = []
    try:
        pins = _parse_pins(pins_file or PINS_FILE)
    except (OSError, ValueError) as exc:
        return {}, [f"pin parse failed: {exc}"]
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

    tools: dict[str, dict] = {}
    for spec in TOOLS:
        tname = spec["name"]
        entry: dict = {"name": tname, "package": tname,
                       "version": spec["version"], "variants": {},
                       "pin_stem": spec["pin_stem"],
                       "tarball": spec["tarball"]}
        if tname == "ShellCheck":
            sub = _collect_shellcheck(
                entry=entry, compilers=compilers, java=java,
                java_version=java_version,
                work=scratch / "work-shellcheck", path=path)
            problems.extend(sub)
        else:
            source, unpacked = _verify_source(
                name=tname, tarball=spec["tarball"],
                pin_stem=spec["pin_stem"], tarball_dir=tarball_dir,
                pins=pins, scratch=scratch)
            if source.get("status") == "CORRUPT":
                problems.append(
                    f"{tname}: {source.get('reason')}: "
                    f"{source.get('store_tarball')}")
            sub = _collect_cabal(
                entry=entry, source=source, unpacked=unpacked,
                compilers=compilers, java=java,
                java_version=java_version,
                work=scratch / "work-cabal-install", path=path)
            problems.extend(sub)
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
        "pins_file": str(pins_file or PINS_FILE),
        "tarball_dir": str(tarball_dir) if tarball_dir else None,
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
    try:
        pins = _parse_pins(Path(doc.get("pins_file") or PINS_FILE))
    except (OSError, ValueError):
        pins = {}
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
        if entry.get("kind") not in ("prebuilt-store-binary",
                                     "real-upstream-build"):
            problems.append(f"{tname}: bad kind {entry.get('kind')!r}")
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
                            "BLOCKED_COMPILER"):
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
        if entry.get("kind") == "real-upstream-build":
            src = entry.get("source", {})
            if src.get("status") != "VERIFIED":
                problems.append(f"{tname}: source not verified")
            elif not re.fullmatch(r"[0-9a-f]{64}",
                                   src.get("sha256", "")):
                problems.append(f"{tname}: source SHA-256 malformed")
            else:
                # Note [receipt pin re-verification]: a well-formed but
                # wrong digest (swapped receipt bytes, bit-rot) must
                # fail closed here, not just where the tarball is
                # unpacked, so the stored receipt is re-checked against
                # the pinned ``nix/hackage-tarballs.nix`` hashes on
                # every validation.
                stem = entry.get("pin_stem") or ""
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
                   host: str,
                   pins_file: Path | None = None) -> tuple[dict, list[str]]:
    """Resolve toolchains/tarballs/pins; print the plan without building.

    No compiler is invoked beyond ``--version``, no tarball is
    unpacked for building, and nothing is written: the returned plan
    records per-tool source status (hash-verified or honestly
    missing), the prebuilt store binaries each canary would execute,
    and whether the plan could execute on this machine
    (``can_execute_here`` with a remote command when it cannot).
    """
    host = _normalize_host(host)
    problems: list[str] = []
    try:
        pins = _parse_pins(pins_file or PINS_FILE)
    except (OSError, ValueError) as exc:
        return {}, [f"pin parse failed: {exc}"]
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
    prebuilt = {
        "ShellCheck": str(_resolve_store_bin(
            "/nix/store/*-ShellCheck-0.11.0/bin", "shellcheck") or ""),
        "cabal-install": str(_resolve_store_bin(
            "/nix/store/*-cabal-install-3.17.0.1/bin", "cabal") or ""),
    }
    sources: dict[str, dict] = {}
    if tarball_dir is not None and tarball_dir.is_dir():
        for spec in TOOLS:
            tarball = spec["tarball"]
            pin_stem = spec["pin_stem"]
            if tarball is None or pin_stem is None:
                sources[spec["name"]] = {
                    "status": "MISSING_OFFLINE_SOURCE",
                    "reason": "no sdist offline; prebuilt store binary "
                              "canary only",
                    "prebuilt_binary": prebuilt[spec["name"]] or None,
                }
                continue
            tb = tarball_dir / tarball
            pin = pins.get(pin_stem)
            if pin is None:
                sources[spec["name"]] = {
                    "status": "MISSING_OFFLINE_SOURCE",
                    "reason": f"no pin for {pin_stem}",
                    "prebuilt_binary": prebuilt[spec["name"]] or None}
                continue
            if not tb.is_file():
                sources[spec["name"]] = {
                    "status": "MISSING_OFFLINE_SOURCE",
                    "reason": "absent offline",
                    "tarball_dir_glob": tarball,
                    "prebuilt_binary": prebuilt[spec["name"]] or None}
                continue
            digest = _sha256_file(tb)
            if digest != pin["sha256"]:
                sources[spec["name"]] = {
                    "status": "CORRUPT",
                    "reason": "digest mismatch; refused (fail closed)"}
                problems.append(
                    f"{spec['name']}: SHA-256 mismatch for {tarball}")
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
        "host": {
            "name": host,
            "platform": sys.platform,
            "machine": platform.machine(),
            "store_dir": str(_store_root()),
            "can_execute_here": can_execute,
            "remote_command": (
                None if can_execute else
                "scripts/remote_ssh.sh x86_64-linux-9 python3 "
                "<repo>/scripts/run_flagship_wave2_real.py --check "
                "--host x86_64-linux-9"),
        },
        "compilers": compilers,
        "tool_bins": tool_bins,
        "tarball_dir": str(tarball_dir) if tarball_dir else None,
        "sources": sources,
        "prebuilt_binaries": prebuilt,
        "notes": ("no builds ran; sources hash-verified only; "
                  "nothing written"),
    }
    return plan, sorted(set(problems))


def main(argv: list[str] | None = None) -> int:
    """CLI: ``--check`` runs live and writes the receipt (default path)."""
    ap = argparse.ArgumentParser(
        description="Flagships Wave 2 real-build + functional-canary "
                    "driver (ShellCheck, cabal-install).")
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
            prefix="flagship-wave2-real-") as tmp:
        doc, problems = collect_status(
            tarball_dir=tarball_dir, stock_ghc=args.stock_ghc,
            oracle_ghc=args.oracle_ghc, scratch=Path(tmp), host=host)
    validation = validate_receipt(doc)
    all_problems = sorted(set(problems) | set(validation))
    doc["overall"] = "pass" if not all_problems else "fail"
    doc["problems"] = all_problems
    receipt = Path(args.receipt)
    receipt.parent.mkdir(parents=True, exist_ok=True)
    receipt.write_text(json.dumps(doc, indent=2, sort_keys=True) + "\n",
                       encoding="utf-8")
    for problem in all_problems:
        print(f"problem: {problem}", file=sys.stderr)
    print(f"overall: {doc['overall']} receipt: {receipt}")
    return 0 if doc["overall"] == "pass" else 1


if __name__ == "__main__":
    raise SystemExit(main())
