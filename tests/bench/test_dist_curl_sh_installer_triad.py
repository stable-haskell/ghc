from __future__ import annotations
"""INV-QUAL-007 triad for the POSIX `curl | sh` release installer.

Slice: ``dist-curl-sh-installer`` (``scripts/install_release.sh``), disjoint
from ``scripts/install_dropin_toolchain.sh``.

Defect framing (regression leg): without a dedicated release installer,
user-side installs of published ``ghc-jvm-<version>-<target>.tar.gz``
bundles had no canonical path that binds OS/arch/libc detection, SHA-256
verification, atomic staging, and idempotent PATH updates; a hand-rolled
``curl | tar`` would install tampered or truncated bytes with zero refusal.
The regression test below is the exact reproducer that fails without the
installer (no ``install_release.sh`` entrypoint, no manifest, no refusal)
and passes with it: a fresh ``file://`` install lands byte-identical
payloads plus a verifiable install manifest and PATH block.

Positive (+) legs: idempotent reinstall (byte-identical manifest), ``--dry-run``
changes nothing, ``--no-modify-path`` leaves rc files alone, ``--uninstall``
removes payload + PATH block (and is itself idempotent), ``--help`` and usage
refusals behave.

Negative (-) legs (all fail closed, zero partial install): tampered archive
(SHA-256 mismatch), truncated archive with a re-bound checksum (extraction
refusal), corrupt inner ``MANIFEST.sha256``, unsupported OS/arch (faked
``uname`` shim), ``--verify-only`` after payload tampering, and a bogus
detached GPG signature (when ``gpg`` exists).

Hygiene scans below are scoped strictly to the slice source
(``scripts/install_release.sh``), never to this triad file, and never touch
global git state.
"""

import hashlib
import os
import platform
import re
import shutil
import stat
import subprocess
import tarfile
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
INSTALLER = ROOT / "scripts" / "install_release.sh"

VERSION = "0.1.0"
# Pinned member mtime (2024-01-01T00:00:00Z) for reproducible fixture bytes.
MTIME = 1704067200
MANIFEST_NAME = "release-install-manifest.txt"
RC_BEGIN = "# >>> ghc-jvm installer >>>"
RC_END = "# <<< ghc-jvm installer <<<"
RUN_TIMEOUT = 120

TOOL_BYTES = b"#!/bin/sh\nprintf 'tool-ok\\n'\n"
PAYLOAD_FILES: dict[str, tuple[bytes, int]] = {
    "bin/ghc-jvm-test-tool": (TOOL_BYTES, 0o755),
    "lib/sample.txt": (b"sample payload\n", 0o644),
    "share/ghc-jvm/note.txt": (b"fixture note\n", 0o644),
}


def host_target() -> str:
    """Canonical artifact tuple for this host (mirrors install_release.sh)."""
    system = platform.system()
    machine = platform.machine().lower()
    if system == "Darwin":
        operating = "darwin"
    elif system == "Linux":
        operating = "linux"
    else:
        pytest.skip("no release artifact for OS %r" % system)
    if machine in ("arm64", "aarch64"):
        arch = "arm64"
    elif machine in ("x86_64", "amd64"):
        arch = "x86_64"
    else:
        pytest.skip("no release artifact for arch %r" % machine)
    if operating == "darwin":
        return "darwin-%s" % arch
    if Path("/etc/alpine-release").is_file():
        return "linux-%s-musl" % arch
    ldd = shutil.which("ldd")
    if ldd is not None:
        try:
            out = subprocess.run(
                [ldd, "--version"], capture_output=True, text=True,
                timeout=30,
            )
            blob = (out.stdout or "") + (out.stderr or "")
            if "musl" in blob.lower():
                return "linux-%s-musl" % arch
        except (OSError, subprocess.SubprocessError):
            pass
    return "linux-%s" % arch


def archive_name(version: str, target: str) -> str:
    return "ghc-jvm-%s-%s.tar.gz" % (version, target)


def sha256_of(path: Path) -> str:
    digest = hashlib.sha256()
    with open(path, "rb") as handle:
        for chunk in iter(lambda: handle.read(1 << 20), b""):
            digest.update(chunk)
    return digest.hexdigest()


def make_dist(
    parent: Path,
    *,
    version: str = VERSION,
    target: str,
    files: dict[str, tuple[bytes, int]] = PAYLOAD_FILES,
    inner_rows: dict[str, str] | None = None,
) -> Path:
    """Build a deterministic fixture dist dir with archive + .sha256."""
    dist = parent / "dist"
    dist.mkdir(parents=True, exist_ok=True)
    top = parent / "stage" / ("ghc-jvm-%s-%s" % (version, target))
    if top.exists():
        shutil.rmtree(top)
    top.mkdir(parents=True)
    for rel, (data, mode) in files.items():
        dest = top / rel
        dest.parent.mkdir(parents=True, exist_ok=True)
        dest.write_bytes(data)
        os.chmod(dest, mode)
    rows = inner_rows
    if rows is None:
        rows = {rel: sha256_of(top / rel) for rel in sorted(files)}
    manifest = "".join(
        "%s  %s\n" % (rows[rel], rel) for rel in sorted(rows)
    )
    (top / "MANIFEST.sha256").write_text(manifest, encoding="utf-8")
    archive = dist / archive_name(version, target)
    members = sorted(
        [p for p in top.rglob("*") if p.is_file()],
        key=lambda p: p.relative_to(top).as_posix(),
    )
    with tarfile.open(archive, "w:gz", format=tarfile.PAX_FORMAT) as tar:
        for path in members:
            info = tar.gettarinfo(str(path), arcname=path.relative_to(top.parent).as_posix())
            info.mtime = MTIME
            info.uid = 0
            info.gid = 0
            info.uname = "root"
            info.gname = "root"
            with open(path, "rb") as handle:
                tar.addfile(info, handle)
    (dist / (archive.name + ".sha256")).write_text(
        "%s  %s\n" % (sha256_of(archive), archive.name), encoding="utf-8"
    )
    return dist


def run_installer(
    *args: str,
    home: Path,
    prepend_path: str | None = None,
) -> subprocess.CompletedProcess[str]:
    env = dict(os.environ)
    env["HOME"] = str(home)
    if prepend_path is not None:
        env["PATH"] = prepend_path + os.pathsep + env.get("PATH", "")
    return subprocess.run(
        ["sh", str(INSTALLER), *args],
        capture_output=True, text=True, timeout=RUN_TIMEOUT,
        stdin=subprocess.DEVNULL, env=env, cwd=str(ROOT),
    )


def rc_files(home: Path) -> list[Path]:
    return [home / ".profile", home / ".zprofile", home / ".bashrc"]


def rc_markers_present(home: Path) -> list[Path]:
    hits = []
    for rc in rc_files(home):
        if rc.is_file() and RC_BEGIN in rc.read_text(encoding="utf-8"):
            hits.append(rc)
    return hits


def install_fixture(
    tmp_path: Path,
    *,
    home_name: str = "home",
    prefix_name: str = "my prefix",
    extra_args: tuple[str, ...] = (),
) -> tuple[Path, Path, Path, subprocess.CompletedProcess[str]]:
    """Fresh file:// install; returns (home, prefix, dist, proc)."""
    target = host_target()
    work = tmp_path / "work"
    dist = make_dist(work, target=target)
    home = tmp_path / home_name
    home.mkdir(parents=True, exist_ok=True)
    prefix = tmp_path / prefix_name
    proc = run_installer(
        "--prefix", str(prefix),
        "--version", VERSION,
        "--base-url", "file://%s" % dist,
        "--yes", *extra_args,
        home=home,
    )
    return home, prefix, dist, proc


# --- regression leg ---------------------------------------------------------

def test_regression_fresh_file_url_install(tmp_path: Path) -> None:
    """Without the installer this entrypoint/manifest/refusal contract fails.

    With it, a fresh ``file://`` install lands byte-identical payloads, an
    executable tool, a verifiable install manifest, and one PATH block.
    """
    home, prefix, dist, proc = install_fixture(tmp_path)
    assert proc.returncode == 0, proc.stderr[-2000:]
    target = host_target()
    assert archive_name(VERSION, target) in proc.stdout

    for rel, (data, mode) in PAYLOAD_FILES.items():
        dest = prefix / rel
        assert dest.is_file(), rel
        assert dest.read_bytes() == data, rel
        assert stat.S_IMODE(dest.stat().st_mode) == mode, rel
    tool = prefix / "bin" / "ghc-jvm-test-tool"
    out = subprocess.run(
        [str(tool)], capture_output=True, text=True, timeout=30,
    )
    assert out.returncode == 0
    assert out.stdout == "tool-ok\n"

    manifest = prefix / MANIFEST_NAME
    assert manifest.is_file()
    rows = manifest.read_text(encoding="utf-8").splitlines()
    # The installed tree keeps the publisher's inner MANIFEST.sha256 as
    # payload alongside the fixture files (the installer's own manifest
    # never lists itself).
    assert MANIFEST_NAME not in manifest.read_text(encoding="utf-8")
    by_rel = {}
    for line in rows:
        digest, rel = line.split(None, 1)
        assert len(digest) == 64
        by_rel[rel] = digest
    assert set(by_rel) == set(PAYLOAD_FILES) | {"MANIFEST.sha256"}
    expected_inner = "".join(
        "%s  %s\n" % (hashlib.sha256(data).hexdigest(), rel)
        for rel, (data, _mode) in sorted(PAYLOAD_FILES.items())
    )
    assert (prefix / "MANIFEST.sha256").read_text(encoding="utf-8") == expected_inner
    for rel, (data, _mode) in PAYLOAD_FILES.items():
        assert by_rel[rel] == hashlib.sha256(data).hexdigest(), rel

    verify = run_installer("--prefix", str(prefix), "--verify-only", home=home)
    assert verify.returncode == 0, verify.stderr[-2000:]

    hits = rc_markers_present(home)
    assert hits, "expected a PATH rc block under the fake HOME"


# --- positive legs ------------------------------------------------------------

def test_positive_install_is_idempotent(tmp_path: Path) -> None:
    home, prefix, dist, first = install_fixture(tmp_path)
    assert first.returncode == 0, first.stderr[-2000:]
    manifest_before = (prefix / MANIFEST_NAME).read_bytes()
    second = run_installer(
        "--prefix", str(prefix),
        "--version", VERSION,
        "--base-url", "file://%s" % dist,
        "--yes", home=home,
    )
    assert second.returncode == 0, second.stderr[-2000:]
    assert (prefix / MANIFEST_NAME).read_bytes() == manifest_before
    for rel, (data, _mode) in PAYLOAD_FILES.items():
        assert (prefix / rel).read_bytes() == data, rel
    for rc in rc_files(home):
        if rc.is_file():
            text = rc.read_text(encoding="utf-8")
            assert text.count(RC_BEGIN) <= 1, rc
            assert text.count(RC_END) <= 1, rc


def test_positive_dry_run_changes_nothing(tmp_path: Path) -> None:
    target = host_target()
    dist = make_dist(tmp_path / "work", target=target)
    home = tmp_path / "home"
    home.mkdir()
    prefix = tmp_path / "my prefix"
    proc = run_installer(
        "--prefix", str(prefix),
        "--version", VERSION,
        "--base-url", "file://%s" % dist,
        "--dry-run", home=home,
    )
    assert proc.returncode == 0, proc.stderr[-2000:]
    assert archive_name(VERSION, target) in proc.stdout
    assert str(prefix) in proc.stdout
    assert not prefix.exists()
    assert rc_markers_present(home) == []
    assert list(home.iterdir()) == []


def test_positive_no_modify_path_leaves_rc_alone(tmp_path: Path) -> None:
    home, prefix, _dist, proc = install_fixture(
        tmp_path, extra_args=("--no-modify-path",))
    assert proc.returncode == 0, proc.stderr[-2000:]
    assert (prefix / "bin" / "ghc-jvm-test-tool").is_file()
    assert rc_markers_present(home) == []
    verify = run_installer("--prefix", str(prefix), "--verify-only", home=home)
    assert verify.returncode == 0, verify.stderr[-2000:]


def test_positive_uninstall_removes_payload_and_path_block(
    tmp_path: Path,
) -> None:
    home, prefix, _dist, proc = install_fixture(tmp_path)
    assert proc.returncode == 0, proc.stderr[-2000:]
    assert rc_markers_present(home), "install should add a PATH block"

    bye = run_installer("--prefix", str(prefix), "--uninstall", home=home)
    assert bye.returncode == 0, bye.stderr[-2000:]
    for rel in PAYLOAD_FILES:
        assert not (prefix / rel).exists(), rel
    assert not (prefix / MANIFEST_NAME).exists()
    assert rc_markers_present(home) == []

    again = run_installer("--prefix", str(prefix), "--uninstall", home=home)
    assert again.returncode == 0, again.stderr[-2000:]


def test_positive_help_and_usage_refusals(tmp_path: Path) -> None:
    home = tmp_path / "home"
    home.mkdir()
    help_proc = run_installer("--help", home=home)
    assert help_proc.returncode == 0
    for flag in ("--prefix", "--version", "--base-url", "--dry-run",
                 "--yes", "--uninstall", "--verify-only",
                 "--no-modify-path", "--help"):
        assert flag in help_proc.stdout + help_proc.stderr, flag
    bogus = run_installer("--bogus", home=home)
    assert bogus.returncode == 2
    conflict = run_installer(
        "--prefix", str(tmp_path / "p"),
        "--uninstall", "--verify-only", home=home,
    )
    assert conflict.returncode == 2
    unsafe = run_installer(
        "--prefix", str(tmp_path / "p"),
        "--version", "../evil", home=home,
    )
    assert unsafe.returncode != 0
    assert not (tmp_path / "p").exists()


def test_positive_installer_posix_hygiene() -> None:
    """Slice-scoped hygiene: the installer is pure POSIX sh, zero Python."""
    text = (ROOT / "scripts" / "install_release.sh").read_text(
        encoding="utf-8")
    assert "set -eu" in text
    lowered = text.lower()
    for marker in ("/usr/bin/python", "/usr/local/bin/python",
                   "/opt/python", "/library/frameworks/python",
                   "/library/python"):
        assert marker not in lowered, marker
    for line in text.splitlines():
        stripped = line.strip()
        if stripped.startswith("#"):
            continue
        # `[[:space:]]` character classes are POSIX; only the `[[ .. ]]`
        # test command is a bashism.
        assert re.search(r"(^|[\s;|&(])\[\[\s", stripped) is None, line
        assert re.search(r"(^|[\s;])\]\](\s|;|$)", stripped) is None, line
        for marker in ("&>", "pipefail", "$RANDOM",
                       "declare ", "pushd", "popd"):
            assert marker not in stripped, (marker, line)
        assert "python" not in stripped.lower(), line
    for line in text.splitlines():
        stripped = line.strip()
        if stripped.startswith("#"):
            continue
        assert not stripped.startswith("local "), line
        assert not stripped.startswith("function "), line
        assert not stripped.startswith("source "), line
    head = subprocess.run(
        ["sh", "-n", str(ROOT / "scripts" / "install_release.sh")],
        capture_output=True, text=True, timeout=30,
    )
    assert head.returncode == 0, head.stderr
    if shutil.which("dash") is not None:
        dash_help = subprocess.run(
            ["dash", str(ROOT / "scripts" / "install_release.sh"),
             "--help"],
            capture_output=True, text=True, timeout=30,
            stdin=subprocess.DEVNULL,
        )
        assert dash_help.returncode == 0, dash_help.stderr[-1000:]
    if shutil.which("shellcheck") is not None:
        lint = subprocess.run(
            ["shellcheck", "-s", "sh",
             str(ROOT / "scripts" / "install_release.sh")],
            capture_output=True, text=True, timeout=120,
        )
        assert lint.returncode == 0, lint.stdout[-3000:]


# --- negative legs ------------------------------------------------------------

def test_negative_bad_checksum_refused_no_partial_install(
    tmp_path: Path,
) -> None:
    """A single tampered byte fails the SHA-256 gate; prefix stays absent."""
    target = host_target()
    dist = make_dist(tmp_path / "work", target=target)
    archive = dist / archive_name(VERSION, target)
    data = bytearray(archive.read_bytes())
    data[len(data) // 2] ^= 0xFF
    archive.write_bytes(bytes(data))
    home = tmp_path / "home"
    home.mkdir()
    prefix = tmp_path / "my prefix"
    proc = run_installer(
        "--prefix", str(prefix),
        "--version", VERSION,
        "--base-url", "file://%s" % dist,
        "--yes", home=home,
    )
    assert proc.returncode != 0
    assert "SHA-256 mismatch" in proc.stderr
    assert not prefix.exists()
    assert rc_markers_present(home) == []


def test_negative_corrupt_archive_refused_no_partial_install(
    tmp_path: Path,
) -> None:
    """A truncated archive with a re-bound checksum fails at extraction."""
    target = host_target()
    dist = make_dist(tmp_path / "work", target=target)
    archive = dist / archive_name(VERSION, target)
    data = archive.read_bytes()
    truncated = data[: max(64, len(data) // 2)]
    archive.write_bytes(truncated)
    (dist / (archive.name + ".sha256")).write_text(
        "%s  %s\n" % (sha256_of(archive), archive.name), encoding="utf-8"
    )
    home = tmp_path / "home"
    home.mkdir()
    prefix = tmp_path / "my prefix"
    proc = run_installer(
        "--prefix", str(prefix),
        "--version", VERSION,
        "--base-url", "file://%s" % dist,
        "--yes", home=home,
    )
    assert proc.returncode != 0
    assert "extraction failed" in proc.stderr
    assert not prefix.exists()
    assert rc_markers_present(home) == []


def test_negative_inner_manifest_mismatch_refused(tmp_path: Path) -> None:
    """A corrupt inner MANIFEST.sha256 fails closed before any install."""
    target = host_target()
    # Honest digests straight from the payload bytes, then corrupt one row.
    tampered_rows = {
        rel: hashlib.sha256(data).hexdigest()
        for rel, (data, _mode) in PAYLOAD_FILES.items()
    }
    tampered_rows["lib/sample.txt"] = "f" * 64
    dist = make_dist(
        tmp_path / "work", target=target, inner_rows=tampered_rows,
    )
    home = tmp_path / "home"
    home.mkdir()
    prefix = tmp_path / "my prefix"
    proc = run_installer(
        "--prefix", str(prefix),
        "--version", VERSION,
        "--base-url", "file://%s" % dist,
        "--yes", home=home,
    )
    assert proc.returncode != 0
    assert "MANIFEST.sha256" in proc.stderr
    assert not prefix.exists()
    assert rc_markers_present(home) == []


def test_negative_unsupported_platform_refused(tmp_path: Path) -> None:
    """A faked `uname` (SunOS/sparc) fails closed before any download."""
    bindir = tmp_path / "fakebin"
    bindir.mkdir()
    real_uname = shutil.which("uname")
    assert real_uname is not None
    shim = bindir / "uname"
    shim_script = (
        "#!/bin/sh\n"
        'case "$1" in\n'
        "  -s) printf 'SunOS\\n' ;;\n"
        "  -m) printf 'sparc\\n' ;;\n"
        '  *) exec "%s" "$@" ;;\n'
        "esac\n"
    ) % real_uname
    shim.write_text(shim_script, encoding="utf-8")
    os.chmod(shim, 0o755)
    target = host_target()
    dist = make_dist(tmp_path / "work", target=target)
    home = tmp_path / "home"
    home.mkdir()
    prefix = tmp_path / "my prefix"
    proc = run_installer(
        "--prefix", str(prefix),
        "--version", VERSION,
        "--base-url", "file://%s" % dist,
        "--yes", home=home,
        prepend_path=str(bindir),
    )
    assert proc.returncode != 0
    assert "unsupported" in proc.stderr.lower()
    assert not prefix.exists()
    assert rc_markers_present(home) == []


def test_negative_verify_only_fails_after_tamper(tmp_path: Path) -> None:
    """`--verify-only` fails closed once a payload byte drifts."""
    home, prefix, _dist, proc = install_fixture(tmp_path)
    assert proc.returncode == 0, proc.stderr[-2000:]
    victim = prefix / "lib" / "sample.txt"
    with open(victim, "ab") as handle:
        handle.write(b"tampered\n")
    verify = run_installer("--prefix", str(prefix), "--verify-only", home=home)
    assert verify.returncode != 0
    assert "mismatch" in verify.stderr.lower()


def test_negative_bogus_signature_refused(tmp_path: Path) -> None:
    """A bogus detached signature fails closed when `gpg` can check it."""
    if shutil.which("gpg") is None:
        pytest.skip("gpg not installed; signature gate untestable here")
    target = host_target()
    dist = make_dist(tmp_path / "work", target=target)
    archive = dist / archive_name(VERSION, target)
    (dist / (archive.name + ".asc")).write_text(
        "not a PGP signature\n", encoding="utf-8"
    )
    home = tmp_path / "home"
    home.mkdir()
    prefix = tmp_path / "my prefix"
    proc = run_installer(
        "--prefix", str(prefix),
        "--version", VERSION,
        "--base-url", "file://%s" % dist,
        "--yes", home=home,
    )
    assert proc.returncode != 0
    assert "signature" in proc.stderr.lower()
    assert not prefix.exists()
    assert rc_markers_present(home) == []
