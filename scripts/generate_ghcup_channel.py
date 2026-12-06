# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Deterministic GHCup channel fragment for ``ghc-jvm`` releases.

Reads the release archive manifests / ``SHA256SUMS`` produced by
``scripts/build_relocatable_archive.py`` and emits a deterministic GHCup
YAML v2 channel fragment ``ghcup-jvm-ghc-<version>.yaml`` covering
``GHCupDownloads.GHC`` across the supported architectures (``A_ARM64``
Darwin/Linux, ``A_64`` Linux/Windows) with ``dlUri``, ``dlSubdir``,
``dlHash`` (SHA-256), ``viTags`` (``latest``, ``JVM-25``),
``viChangeLog``, and ``viPostInstall``.

Only the Python standard library is used and every emitted byte is
deterministic: fixed key order, two-space indentation, LF newlines, and
no timestamps. A strict ``--verify`` mode re-parses the fragment and
fails closed on YAML syntax/structure violations, non-64-hex or
mismatched SHA-256 digests against the staged tarballs, non-monotonic
semver / GHCup tag-rule violations, non-HTTPS ``dlUri`` values, or
missing platform coverage.

Usage::

    python3 scripts/generate_ghcup_channel.py \\
        --dist-dir dist --version 0.1.0 \\
        --base-uri https://downloads.example.invalid/ghc-jvm/0.1.0 \\
        --changelog https://example.invalid/ghc-jvm/notes/0.1.0 \\
        --output dist/ghcup-jvm-ghc-0.1.0.yaml
    python3 scripts/generate_ghcup_channel.py --verify \\
        --channel dist/ghcup-jvm-ghc-0.1.0.yaml --dist-dir dist
    python3 scripts/generate_ghcup_channel.py --verify \\
        --channel dist/ghcup-jvm-ghc-0.1.1.yaml --dist-dir dist \\
        --previous dist/ghcup-jvm-ghc-0.1.0.yaml
"""

from __future__ import annotations

import argparse
import hashlib
import json
import re
import sys
from pathlib import Path

# Note [GHCup channel fragment]
# The fragment covers exactly one released version under
# ``GHCupDownloads.GHC.<version>``. ``viTags``/``viChangeLog``/
# ``viPostInstall`` are per-version GHCup version-info keys; the arch
# cells map this repository's relocatable target triples onto GHCup's
# (architecture, platform) grid. The emitter only writes a strict YAML
# subset (mappings, ``-`` sequences, ``|`` literal blocks, double-quoted
# scalars); the verifier parses exactly that subset and rejects anything
# outside it. See Note [Deterministic channel bytes].

# Note [Deterministic channel bytes]
# Key order is hardcoded (never insertion- or filesystem-ordered), scalars
# are JSON-compatible double-quoted strings, indentation is two spaces,
# and the file ends with exactly one newline. Two generations from the
# same inputs are byte-identical.

# This repository's relocatable target triple -> (GHCup arch, GHCup OS).
TARGET_CELLS = (
    ("darwin-arm64", "A_ARM64", "Darwin"),
    ("linux-arm64", "A_ARM64", "Linux"),
    ("linux-x86_64", "A_64", "Linux"),
    ("windows-x86_64", "A_64", "Windows"),
)

REQUIRED_TAGS = ("JVM-25", "latest")

# Note [B3 hoisted channel constants]
# ``sorted(REQUIRED_TAGS)`` and the per-target archive/subdir names used to
# be recomputed on every verification leaf (4x per channel). The sorted
# tags are a module constant and the per-target names are built once per
# ``verify_channel`` call, so verification stays a single pass over the
# four platform cells with O(1) lookups throughout.
REQUIRED_TAGS_SORTED = sorted(REQUIRED_TAGS)

FORMAT = "ghcup-channel-v2"
TOOL = "ghc-jvm-ghc"
JVM_SERIES = 25

_SEMVER_RE = re.compile(r"^(0|[1-9][0-9]*)\.(0|[1-9][0-9]*)\.(0|[1-9][0-9]*)$")
_HEX64_RE = re.compile(r"^[0-9a-f]{64}$")
_TAG_RE = re.compile(r"^[A-Za-z0-9_.+-]+$")

DEFAULT_POST_INSTALL = (
    "Verify the archive SHA-256 against SHA256SUMS, unpack into the install "
    "prefix, then run bin/jvm-unknown-java25-ghc --version to confirm the "
    "relocated toolchain launches."
)


def _fail(errors: list, message: str) -> None:
    errors.append(message)


def parse_semver(version: str) -> tuple:
    """Parse strict ``X.Y.Z`` semver; raise ``ValueError`` when invalid."""
    match = _SEMVER_RE.match(version)
    if not match:
        raise ValueError("not strict X.Y.Z semver: %r" % (version,))
    return (int(match.group(1)), int(match.group(2)), int(match.group(3)))


def top_name(version: str, target: str) -> str:
    return "ghc-jvm-%s-%s" % (version, target)


def archive_name(version: str, target: str) -> str:
    return top_name(version, target) + ".tar.gz"


def channel_name(version: str) -> str:
    return "ghcup-jvm-ghc-%s.yaml" % version


def sha256_of(path: Path) -> str:
    digest = hashlib.sha256()
    with open(path, "rb") as handle:
        for chunk in iter(lambda: handle.read(1 << 20), b""):
            digest.update(chunk)
    return digest.hexdigest()


def _quote(text: str) -> str:
    # JSON-compatible double-quoted scalar (valid YAML subset).
    return json.dumps(text, ensure_ascii=False)


def _literal_block(text: str, indent: int) -> list:
    pad = " " * indent
    lines = ["|"]
    for line in text.splitlines() or [""]:
        lines.append(pad + line if line.strip() else "")
    return lines


def render_channel(version: str, base_uri: str, changelog: str,
                   post_install: str, cells: list) -> str:
    """Render the deterministic channel fragment text.

    ``cells`` holds ``(arch, platform, filename, subdir, digest)`` tuples
    in ``TARGET_CELLS`` order.
    """
    # See Note [Deterministic channel bytes].
    lines = [
        "# ghc-jvm GHCup channel fragment for %s %s." % (TOOL, version),
        "# Generated by scripts/generate_ghcup_channel.py; do not edit.",
        "# See Note [GHCup channel fragment].",
        "format: %s" % _quote(FORMAT),
        "tool: %s" % _quote(TOOL),
        "version: %s" % _quote(version),
        "GHCupDownloads:",
        '  GHC:',
        "    %s:" % _quote(version),
        '      viTags:',
    ]
    for tag in REQUIRED_TAGS:
        lines.append('        - %s' % _quote(tag))
    lines.append("      viChangeLog: %s" % _quote(changelog))
    # See Note [B3 hoisted channel constants]: expand the literal block
    # once instead of twice.
    post_block = _literal_block(post_install, 8)
    lines.append("      viPostInstall: %s" % post_block[0])
    for extra in post_block[1:]:
        lines.append(extra)
    grouped: dict = {}
    for arch, platform, filename, subdir, digest in cells:
        grouped.setdefault(arch, []).append(
            (platform, filename, subdir, digest))
    for arch in ("A_ARM64", "A_64"):
        lines.append('      "%s":' % arch)
        for platform, filename, subdir, digest in grouped.get(arch, []):
            lines.append('        "%s":' % platform)
            lines.append("          dlUri: %s"
                         % _quote(base_uri + "/" + filename))
            lines.append("          dlSubdir: %s" % _quote(subdir))
            lines.append("          dlHash: %s" % _quote(digest))
    lines.append("")
    return "\n".join(lines)


# ---------------------------------------------------------------------------
# Minimal strict YAML-subset parser (verifier side).
# ---------------------------------------------------------------------------

def _parse_scalar(token: str, lineno: int) -> str:
    token = token.strip()
    if len(token) >= 2 and token.startswith('"') and token.endswith('"'):
        try:
            value = json.loads(token)
        except ValueError:
            raise ValueError("line %d: bad quoted scalar" % lineno)
        if not isinstance(value, str):
            raise ValueError("line %d: bad quoted scalar" % lineno)
        return value
    if not token or token[0] in "\"'|>":
        raise ValueError("line %d: bad scalar %r" % (lineno, token))
    if "#" in token:
        raise ValueError("line %d: bad scalar %r" % (lineno, token))
    return token


def parse_subset_yaml(text: str) -> dict:
    """Parse the strict emitter YAML subset into nested dicts/lists/strings.

    Supports ``key: value`` / ``key:`` mappings, ``- item`` sequences, and
    ``key: |`` literal blocks with two-space-equivalent indentation. Raises
    ``ValueError`` on anything outside the subset.
    """
    root: dict = {}
    # Stack of (indent, container); container is dict or list.
    stack: list = [(-1, root)]
    lines = text.splitlines()
    index = 0
    while index < len(lines):
        lineno = index + 1
        raw = lines[index]
        index += 1
        if not raw.strip() or raw.strip().startswith("#"):
            continue
        indent = len(raw) - len(raw.lstrip(" "))
        if "\t" in raw[:indent]:
            raise ValueError("line %d: tab indentation" % lineno)
        stripped = raw.strip()
        while len(stack) > 1 and indent <= stack[-1][0]:
            stack.pop()
        parent = stack[-1][1]
        if stripped == "|":
            raise ValueError("line %d: stray literal block" % lineno)
        if stripped.startswith("- "):
            if not isinstance(parent, list):
                raise ValueError("line %d: sequence item outside list"
                                 % lineno)
            parent.append(_parse_scalar(stripped[2:], lineno))
            continue
        if stripped.startswith("-") and stripped != "-":
            raise ValueError("line %d: bad sequence item" % lineno)
        if stripped == "-":
            raise ValueError("line %d: empty sequence item" % lineno)
        if ":" not in stripped:
            raise ValueError("line %d: expected 'key:' mapping" % lineno)
        key, _, rest = stripped.partition(":")
        key = key.strip()
        if not key or not _TAG_RE.match(key.replace(" ", "")) or " " in key:
            # Keys are simple identifiers (GHCup arches/platforms) or
            # double-quoted scalars.
            if key.startswith('"'):
                key = _parse_scalar(key, lineno)
            else:
                raise ValueError("line %d: bad mapping key %r" % (lineno, key))
        rest = rest.strip()
        if isinstance(parent, list):
            raise ValueError("line %d: mapping entry inside list" % lineno)
        if key in parent:
            raise ValueError("line %d: duplicate key %r" % (lineno, key))
        if rest == "|":
            block_indent = None
            block: list = []
            while index < len(lines):
                cont = lines[index]
                if not cont.strip():
                    block.append("")
                    index += 1
                    continue
                cindent = len(cont) - len(cont.lstrip(" "))
                if cindent <= indent:
                    break
                if block_indent is None:
                    block_indent = cindent
                block.append(cont[block_indent:] if
                             len(cont) >= block_indent else cont.lstrip(" "))
                index += 1
            while block and block[-1] == "":
                block.pop()
            parent[key] = "\n".join(block) + ("\n" if block else "")
            continue
        if rest == "":
            # Nested mapping or sequence: decided by the next line, but we
            # must create a placeholder now. Peek ahead.
            nxt = index
            child: object = {}
            while nxt < len(lines):
                nraw = lines[nxt]
                if not nraw.strip() or nraw.strip().startswith("#"):
                    nxt += 1
                    continue
                nindent = len(nraw) - len(nraw.lstrip(" "))
                if nindent <= indent:
                    break
                if nraw.strip().startswith("-"):
                    child = []
                break
            parent[key] = child
            stack.append((indent, child))
            continue
        parent[key] = _parse_scalar(rest, lineno)
    return root


# ---------------------------------------------------------------------------
# Digest + manifest cross-checks.
# ---------------------------------------------------------------------------

def read_sums(dist_dir: Path) -> dict:
    """Read ``SHA256SUMS`` (``<hex>  <file>`` per line); empty when absent."""
    sums_file = dist_dir / "SHA256SUMS"
    sums: dict = {}
    if not sums_file.is_file():
        return sums
    for lineno, line in enumerate(sums_file.read_text(
            encoding="utf-8").splitlines(), 1):
        if not line.strip():
            continue
        parts = line.split()
        if len(parts) != 2 or not _HEX64_RE.match(parts[0]):
            raise ValueError("SHA256SUMS line %d malformed" % lineno)
        sums[parts[1]] = parts[0]
    return sums


def collect_cells(dist_dir: Path, version: str, errors: list) -> list | None:
    """Resolve every platform cell against staged tarballs; fail closed."""
    try:
        sums = read_sums(dist_dir)
    except ValueError as exc:
        _fail(errors, "SHA256SUMS unreadable: %s" % exc)
        return None
    cells = []
    for target, _arch, _platform in TARGET_CELLS:
        name = archive_name(version, target)
        path = dist_dir / name
        if not path.is_file():
            _fail(errors, "missing platform archive: %s" % name)
            continue
        digest = sha256_of(path)
        if name in sums and sums[name] != digest:
            _fail(errors, "SHA256SUMS mismatch for %s" % name)
            continue
        manifest_file = dist_dir / (name + ".relocation.json")
        if manifest_file.is_file():
            try:
                manifest = json.loads(manifest_file.read_text(
                    encoding="utf-8"))
            except ValueError:
                _fail(errors, "relocation manifest unreadable for %s" % name)
                continue
            if manifest.get("sha256") != digest:
                _fail(errors, "relocation manifest mismatch for %s" % name)
                continue
            if manifest.get("version") != version:
                _fail(errors, "relocation manifest version drift for %s"
                      % name)
                continue
        cells.append((_arch, _platform, name, top_name(version, target),
                      digest))
    if errors:
        return None
    if len(cells) != len(TARGET_CELLS):
        _fail(errors, "platform coverage incomplete")
        return None
    return cells


# ---------------------------------------------------------------------------
# Strict verifier.
# ---------------------------------------------------------------------------

def _check_https(uri: object, where: str, errors: list) -> None:
    if not isinstance(uri, str) or not uri.startswith("https://"):
        _fail(errors, "non-HTTPS dlUri at %s" % where)


def verify_channel(channel_file: Path, dist_dir: Path,
                   previous_file: Path | None) -> list:
    """Strict ``--verify`` validator; returns error strings (empty when OK)."""
    errors: list = []
    try:
        text = channel_file.read_text(encoding="utf-8")
    except OSError as exc:
        return ["channel unreadable: %s" % exc]
    try:
        doc = parse_subset_yaml(text)
    except ValueError as exc:
        return ["YAML syntax error: %s" % exc]
    if set(doc.keys()) != {"format", "tool", "version", "GHCupDownloads"}:
        return ["bad top-level keys: %s" % sorted(doc.keys())]
    if doc["format"] != FORMAT:
        _fail(errors, "bad format: %r" % (doc.get("format"),))
    if doc["tool"] != TOOL:
        _fail(errors, "bad tool: %r" % (doc.get("tool"),))
    version = doc["version"]
    try:
        current = parse_semver(version) if isinstance(version, str) else None
    except ValueError:
        current = None
    if current is None:
        _fail(errors, "bad version (want strict X.Y.Z semver): %r" % (version,))
        return errors
    if channel_file.name != channel_name(version):
        _fail(errors, "channel filename %r does not match version %r"
              % (channel_file.name, version))
    downloads = doc["GHCupDownloads"]
    if not isinstance(downloads, dict) or set(downloads.keys()) != {"GHC"}:
        _fail(errors, "GHCupDownloads must hold exactly {GHC}")
        return errors
    versions = downloads["GHC"]
    if not isinstance(versions, dict) or list(versions.keys()) != [version]:
        _fail(errors, "GHC map must hold exactly version %r" % (version,))
        return errors
    entry = versions[version]
    if not isinstance(entry, dict):
        _fail(errors, "version entry %r is not a mapping" % (version,))
        return errors
    if set(entry.keys()) != {"viTags", "viChangeLog", "viPostInstall",
                             "A_ARM64", "A_64"}:
        _fail(errors, "bad version-entry keys: %s" % sorted(entry.keys()))
        return errors
    tags = entry["viTags"]
    if not isinstance(tags, list) or sorted(tags) != REQUIRED_TAGS_SORTED \
            or len(tags) != len(REQUIRED_TAGS):
        _fail(errors, "viTags must be exactly %s" % (list(REQUIRED_TAGS),))
    elif any(not isinstance(tag, str) or not _TAG_RE.match(tag)
             for tag in tags):
        _fail(errors, "viTags holds a malformed GHCup tag")
    changelog = entry["viChangeLog"]
    if not isinstance(changelog, str) or not changelog.startswith("https://"):
        _fail(errors, "viChangeLog must be a non-empty HTTPS URL")
    post = entry["viPostInstall"]
    if not isinstance(post, str) or not post.strip():
        _fail(errors, "viPostInstall must be non-empty")
    expected_cells = {(arch, platform): (target) for target, arch, platform
                      in TARGET_CELLS}
    # See Note [B3 hoisted channel constants]: per-target file names are
    # derived once, not recomputed on every platform leaf.
    archive_by_target = {
        target: archive_name(version, target) for target, _, _ in TARGET_CELLS
    }
    subdir_by_target = {
        target: top_name(version, target) for target, _, _ in TARGET_CELLS
    }
    seen: set = set()
    try:
        sums = read_sums(dist_dir)
    except ValueError as exc:
        _fail(errors, "SHA256SUMS unreadable: %s" % exc)
        sums = {}
    for arch, want_platforms in (("A_ARM64", ("Darwin", "Linux")),
                                 ("A_64", ("Linux", "Windows"))):
        node = entry.get(arch)
        if not isinstance(node, dict) or set(node.keys()) != set(
                want_platforms):
            _fail(errors, "%s must cover exactly %s"
                  % (arch, list(want_platforms)))
            continue
        for platform in want_platforms:
            where = "%s/%s" % (arch, platform)
            leaf = node.get(platform)
            if not isinstance(leaf, dict) or set(leaf.keys()) != {
                    "dlUri", "dlSubdir", "dlHash"}:
                _fail(errors, "bad leaf keys at %s" % where)
                continue
            seen.add((arch, platform))
            target = expected_cells[(arch, platform)]
            name = archive_by_target[target]
            want_subdir = subdir_by_target[target]
            _check_https(leaf.get("dlUri"), where, errors)
            if isinstance(leaf.get("dlUri"), str) and \
                    not leaf["dlUri"].endswith("/" + name):
                _fail(errors, "dlUri at %s must end with /%s" % (where, name))
            if leaf.get("dlSubdir") != want_subdir:
                _fail(errors, "dlSubdir at %s must be %r"
                      % (where, want_subdir))
            digest = leaf.get("dlHash")
            if not isinstance(digest, str) or not _HEX64_RE.match(digest):
                _fail(errors, "dlHash at %s must be 64 lowercase hex"
                      % where)
                continue
            path = dist_dir / name
            if not path.is_file():
                _fail(errors, "missing platform archive: %s" % name)
                continue
            actual = sha256_of(path)
            if digest != actual:
                _fail(errors, "digest mismatch for %s" % name)
                continue
            if name in sums and sums[name] != actual:
                _fail(errors, "SHA256SUMS mismatch for %s" % name)
    if seen != set(expected_cells.keys()):
        _fail(errors, "platform coverage incomplete: %s"
              % sorted(expected_cells.keys() - seen))
    if previous_file is not None and not errors:
        try:
            prev_text = previous_file.read_text(encoding="utf-8")
            prev_doc = parse_subset_yaml(prev_text)
            prev_version = prev_doc.get("version")
            prev = parse_semver(prev_version)
        except (OSError, ValueError) as exc:
            _fail(errors, "previous channel unreadable: %s" % exc)
            prev = None
        if prev is not None and not current > prev:
            _fail(errors, "version %r is not newer than previous %r "
                  "(duplicate or backwards semver)"
                  % (version, prev_version))
    return errors


# ---------------------------------------------------------------------------
# CLI.
# ---------------------------------------------------------------------------

def parse_args(argv=None):
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--dist-dir", default=None,
                        help="directory holding ghc-jvm-*.tar.gz, "
                        "SHA256SUMS, and .relocation.json manifests")
    parser.add_argument("--version", default=None)
    parser.add_argument("--base-uri", default=None,
                        help="HTTPS base URI archives are served from")
    parser.add_argument("--changelog", default=None,
                        help="HTTPS viChangeLog URL for this release")
    parser.add_argument("--post-install", default=DEFAULT_POST_INSTALL)
    parser.add_argument("--output", default=None)
    parser.add_argument("--channel", default=None,
                        help="channel fragment to verify")
    parser.add_argument("--previous", default=None,
                        help="previous channel fragment for semver monotonicity")
    parser.add_argument("--verify", action="store_true")
    return parser.parse_args(argv)


def main(argv=None) -> int:
    args = parse_args(argv)
    if args.verify:
        if not args.channel or not args.dist_dir:
            print("error: --verify requires --channel and --dist-dir",
                  file=sys.stderr)
            return 2
        errors = verify_channel(Path(args.channel), Path(args.dist_dir),
                                Path(args.previous)
                                if args.previous else None)
        for error in errors:
            print("verify: %s" % error, file=sys.stderr)
        if errors:
            return 1
        print("verify: %s OK" % args.channel)
        return 0

    missing = [flag for flag, value in
               (("--dist-dir", args.dist_dir), ("--version", args.version),
                ("--base-uri", args.base_uri), ("--changelog", args.changelog),
                ("--output", args.output)) if not value]
    if missing:
        print("error: generation requires %s" % " ".join(missing),
              file=sys.stderr)
        return 2
    errors: list = []
    try:
        parse_semver(args.version)
    except ValueError as exc:
        print("error: %s" % exc, file=sys.stderr)
        return 2
    if not args.base_uri.startswith("https://"):
        print("error: --base-uri must be HTTPS", file=sys.stderr)
        return 2
    if not args.changelog.startswith("https://"):
        print("error: --changelog must be HTTPS", file=sys.stderr)
        return 2
    output = Path(args.output)
    if output.name != channel_name(args.version):
        print("error: --output must be named %s"
              % channel_name(args.version), file=sys.stderr)
        return 2
    dist_dir = Path(args.dist_dir)
    cells = collect_cells(dist_dir, args.version, errors)
    if cells is None:
        for error in errors:
            print("error: %s" % error, file=sys.stderr)
        return 1
    # Base URI has no trailing slash; filenames never contain spaces.
    text = render_channel(args.version, args.base_uri.rstrip("/"),
                          args.changelog, args.post_install, cells)
    output.parent.mkdir(parents=True, exist_ok=True)
    output.write_text(text, encoding="utf-8")
    post = verify_channel(output, dist_dir, None)
    if post:
        for error in post:
            print("verify: %s" % error, file=sys.stderr)
        try:
            output.unlink()
        except OSError:
            pass
        return 1
    print("channel: %s" % output)
    return 0


if __name__ == "__main__":
    sys.exit(main())
