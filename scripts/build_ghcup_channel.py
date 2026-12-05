# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Verified ``ghcup`` YAML metadata channel for ``ghc-jvm`` releases.

Reads the relocatable archives produced by
``scripts/build_relocatable_archive.py`` (plus their ``SHA256SUMS`` and
in-archive ``MANIFEST.sha256``), and emits a ``ghcup`` v0.0.8+ compatible
channel YAML mapping (``ghc`` / ``toolRequirements`` / ``viTags`` /
per-platform download URIs, ``dlSubdir``, SHA-256 ``dlHash``,
``viChangeLog``, ``viSource``) covering all four platform triples
(``A_ARM64`` Darwin, ``A_64`` Linux, ``A_ARM64`` Linux, ``A_64``
Windows). ``--verify`` re-checks a channel file fail-closed against the
archives on disk. Only the Python standard library is used and no
network access is performed: every digest is recomputed locally.

Usage::

    python3 scripts/build_ghcup_channel.py --version 0.1.0 \\
        --dist-dir dist --base-url https://downloads.example.com/ghc-jvm \\
        --output dist/ghcup-0.1.0.yaml
    python3 scripts/build_ghcup_channel.py --verify \\
        --input dist/ghcup-0.1.0.yaml --dist-dir dist
"""

from __future__ import annotations

import argparse
import re
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(ROOT / "scripts"))
from build_relocatable_archive import (  # noqa: E402
    TARGETS,
    _top_name,
    sha256_of,
    verify_archive,
)

# Note [ghcup channel schema]
# The channel file is a strict subset of YAML (2-space indented mappings,
# ``key: scalar`` pairs, flow lists such as ``[Latest]``, and ``- item``
# block sequences; see ``parse_channel_yaml``). A version entry carries
# exactly the keys ``viTags``, ``viChangeLog``, ``viSource``,
# ``toolRequirements`` and ``viArch``; ``viArch`` nests ghcup arch
# (``A_64``/``A_ARM64``) over OS (``Darwin``/``Linux``/``Windows``) down
# to exactly ``{dlUri, dlSubdir, dlHash}`` leaves. Anything outside this
# shape -- unknown keys, missing platforms, block scalars, anchors,
# duplicate keys -- is refused fail-closed so a hand-edited or
# truncated channel can never ship an unverified download.

# (archive target triple, ghcup arch, ghcup OS, toolRequirements key)
PLATFORMS = (
    ("darwin-arm64", "A_ARM64", "Darwin"),
    ("linux-x86_64", "A_64", "Linux"),
    ("linux-arm64", "A_ARM64", "Linux"),
    ("windows-x86_64", "A_64", "Windows"),
)

REQUIRED_ARCH_OS = frozenset(
    (arch, plat) for _, arch, plat in PLATFORMS
)

# Note [Precompiled single-pass scanners]: O(1) target membership for the
# per-platform build loop instead of a linear tuple scan.
_TARGET_SET = frozenset(TARGETS)

VERSION_RE = re.compile(r"^[0-9]+\.[0-9]+\.[0-9]+(?:[._-][A-Za-z0-9._-]+)?$")
HEX64_RE = re.compile(r"^[0-9a-f]{64}$")
FLOW_LIST_RE = re.compile(r"^\[(?P<body>[A-Za-z0-9_, \t.-]*)\]$")
# Note [Precompiled single-pass scanners]: the patterns below are compiled
# once at import so the per-line YAML scans stay O(N) in the input size
# instead of recompiling on every line.
_YAML_UNQUOTED_RE = re.compile(r"[^A-Za-z0-9_@%/:.,+~?#&=-]")
_MAPPING_LINE_RE = re.compile(r"^(?P<key>[A-Za-z0-9_.-]+):(?P<rest>.*)$")
_VERSION_HEADER_RE = re.compile(r"^  ([A-Za-z0-9_.-]+):\s*$")

TOP_KEYS = frozenset({"ghc"})
ENTRY_KEYS = frozenset(
    {"viTags", "viChangeLog", "viSource", "toolRequirements", "viArch"}
)
LEAF_KEYS = frozenset({"dlUri", "dlSubdir", "dlHash"})

DEFAULT_BASE_URL = "https://example.com/ghc-jvm"


def archive_name(version: str, target: str) -> str:
    """Archive file name for a version/target pair."""
    return "%s.tar.gz" % _top_name(version, target)


def _check_url(url: str, what: str) -> list:
    """Fail-closed URL check: https/file only, no traversal or spaces."""
    # See Note [ghcup channel schema].
    errors: list = []
    if url.startswith("https://"):
        rest = url[len("https://"):]
    elif url.startswith("file://"):
        rest = url[len("file://"):]
    else:
        return ["%s has non-https/file scheme: %r" % (what, url)]
    if not rest:
        errors.append("%s is empty: %r" % (what, url))
    if ".." in Path(rest.split("?", 1)[0].split("#", 1)[0]).parts:
        errors.append("%s contains path traversal: %r" % (what, url))
    if any(ch.isspace() or ch == "\\" for ch in url):
        errors.append("%s contains whitespace or backslash: %r" % (what, url))
    return errors


def _check_version(version: str) -> list:
    if not VERSION_RE.match(version):
        return ["malformed version: %r" % version]
    return []


def _yaml_quote(value: str) -> str:
    if value == "" or _YAML_UNQUOTED_RE.search(value):
        return "'%s'" % value.replace("'", "''")
    return value


def _yaml_scalar(value: object, key: str) -> str:
    if not isinstance(value, str):
        raise ValueError("non-string scalar at %s" % key)
    return _yaml_quote(value)


# Note [Deterministic channel bytes]
# Emission walks ``PLATFORMS`` and sorted version keys with fixed
# 2-space indentation and a trailing newline, so the same inputs always
# produce identical channel bytes.


def emit_channel(versions: dict) -> str:
    """Render the channel mapping to YAML text (keys sorted)."""
    lines = [
        "# Generated by scripts/build_ghcup_channel.py; do not edit.",
        "ghc:",
    ]
    for version in sorted(versions):
        entry = versions[version]
        lines.append("  %s:" % version)
        tags = entry["viTags"]
        lines.append(
            "    viTags: [%s]" % ", ".join(tags)
        )
        lines.append(
            "    viChangeLog: %s"
            % _yaml_scalar(entry["viChangeLog"], "viChangeLog")
        )
        lines.append(
            "    viSource: %s" % _yaml_scalar(entry["viSource"], "viSource")
        )
        lines.append("    toolRequirements:")
        for plat in sorted(entry["toolRequirements"]):
            reqs = entry["toolRequirements"][plat]
            lines.append(
                "      %s: [%s]" % (plat, ", ".join(reqs))
            )
        lines.append("    viArch:")
        for arch in sorted(entry["viArch"]):
            lines.append("      %s:" % arch)
            for plat in sorted(entry["viArch"][arch]):
                leaf = entry["viArch"][arch][plat]
                lines.append("        %s:" % plat)
                lines.append(
                    "          dlUri: %s"
                    % _yaml_scalar(leaf["dlUri"], "dlUri")
                )
                lines.append(
                    "          dlSubdir: %s"
                    % _yaml_scalar(leaf["dlSubdir"], "dlSubdir")
                )
                lines.append(
                    "          dlHash: %s"
                    % _yaml_scalar(leaf["dlHash"], "dlHash")
                )
    return "\n".join(lines) + "\n"


def parse_channel_yaml(text: str) -> tuple:
    """Parse the strict channel subset; return (doc, errors).

    Rejects tabs, duplicate keys, bad indentation, block scalars,
    anchors, and anything that is not a mapping/scalar/flow-list line.
    """
    # See Note [ghcup channel schema].
    root: dict = {}
    stack: list = [(root, -1)]
    errors: list = []
    seen: dict = {}
    for lineno, raw in enumerate(text.splitlines(), 1):
        if not raw.strip() or raw.strip().startswith("#"):
            continue
        if "\t" in raw:
            errors.append("line %d: tab indentation refused" % lineno)
            continue
        indent = len(raw) - len(raw.lstrip(" "))
        if raw.strip().startswith("- "):
            content = raw.strip()[2:].strip()
            while stack and indent <= stack[-1][1]:
                stack.pop()
            if not stack:
                errors.append("line %d: sequence outside mapping" % lineno)
                continue
            parent = stack[-1][0]
            if not isinstance(parent, list):
                errors.append(
                    "line %d: sequence item without sequence key" % lineno
                )
                continue
            parent.append(_flow_scalar(content, lineno, errors))
            continue
        match = _MAPPING_LINE_RE.match(raw.strip())
        if match is None:
            errors.append("line %d: malformed mapping line" % lineno)
            continue
        key = match.group("key")
        rest = match.group("rest").strip()
        while stack and indent <= stack[-1][1]:
            stack.pop()
        if not stack:
            errors.append("line %d: key outside document" % lineno)
            continue
        parent, _ = stack[-1]
        if not isinstance(parent, dict):
            errors.append("line %d: key inside sequence" % lineno)
            continue
        path = _path_of(stack, key)
        if (id(parent), key) in seen:
            errors.append("line %d: duplicate key %r" % (lineno, path))
            continue
        seen[(id(parent), key)] = lineno
        if rest == "":
            child: object = {}
            parent[key] = child
            stack.append((child, indent))
        elif rest == "|":
            errors.append("line %d: block scalars refused" % lineno)
            parent[key] = ""
        elif rest.startswith("["):
            flow = FLOW_LIST_RE.match(rest)
            if flow is None:
                errors.append("line %d: malformed flow list" % lineno)
                parent[key] = []
            else:
                body = flow.group("body").strip()
                parent[key] = (
                    []
                    if not body
                    else [
                        _flow_scalar(item.strip(), lineno, errors)
                        for item in body.split(",")
                    ]
                )
        elif rest.startswith(("&", "*")):
            errors.append("line %d: anchors refused" % lineno)
            parent[key] = rest
        else:
            parent[key] = _flow_scalar(rest, lineno, errors)
    return root, errors


def _path_of(stack: list, key: str) -> str:
    return "ghc.%s" % key if len(stack) == 2 else key


def _flow_scalar(token: str, lineno: int, errors: list) -> str:
    token = token.strip()
    if len(token) >= 2 and token[0] == token[-1] and token[0] in ("'", '"'):
        return token[1:-1].replace("''", "'")
    if token.startswith(("[", "{", "|", "&", "*", "- ")):
        errors.append("line %d: unsupported YAML construct" % lineno)
    return token


def verify_channel_doc(doc: object, dist_dir: Path) -> list:
    """Structural + digest verification of a parsed channel doc."""
    # See Note [ghcup channel schema].
    errors: list = []
    if not isinstance(doc, dict):
        return ["channel root is not a mapping"]
    for key in sorted(doc):
        if key not in TOP_KEYS:
            errors.append("unknown top-level key: %r" % key)
    ghc = doc.get("ghc")
    if not isinstance(ghc, dict) or not ghc:
        return errors + ["channel has no ghc version entries"]
    for version in sorted(ghc):
        errors.extend(_check_version(version))
        entry = ghc[version]
        if not isinstance(entry, dict):
            errors.append("version %s entry is not a mapping" % version)
            continue
        for key in sorted(entry):
            if key not in ENTRY_KEYS:
                errors.append(
                    "version %s: unknown key %r" % (version, key)
                )
        for key in sorted(ENTRY_KEYS):
            if key not in entry:
                errors.append("version %s: missing key %r" % (version, key))
        if errors and any("missing key" in e for e in errors):
            continue
        tags = entry.get("viTags")
        if not isinstance(tags, list) or not tags or not all(
            isinstance(tag, str) and tag for tag in tags
        ):
            errors.append("version %s: viTags must be a non-empty list" % version)
        for field in ("viChangeLog", "viSource"):
            url = entry.get(field)
            if not isinstance(url, str):
                errors.append(
                    "version %s: %s is not a string" % (version, field)
                )
            else:
                errors.extend(
                    _check_url(url, "version %s %s" % (version, field))
                )
        reqs = entry.get("toolRequirements")
        if not isinstance(reqs, dict):
            errors.append(
                "version %s: toolRequirements is not a mapping" % version
            )
        errors.extend(
            _verify_arch(version, entry.get("viArch"), dist_dir)
        )
    return errors


def _verify_arch(version: str, vi_arch: object, dist_dir: Path) -> list:
    errors: list = []
    if not isinstance(vi_arch, dict):
        return ["version %s: viArch is not a mapping" % version]
    found = set()
    for arch in sorted(vi_arch):
        node = vi_arch[arch]
        if not isinstance(node, dict):
            errors.append(
                "version %s: viArch.%s is not a mapping" % (version, arch)
            )
            continue
        for plat in sorted(node):
            found.add((arch, plat))
            leaf = node[plat]
            if not isinstance(leaf, dict):
                errors.append(
                    "version %s: viArch.%s.%s is not a mapping"
                    % (version, arch, plat)
                )
                continue
            for key in sorted(leaf):
                if key not in LEAF_KEYS:
                    errors.append(
                        "version %s %s/%s: unknown key %r"
                        % (version, arch, plat, key)
                    )
            for key in sorted(LEAF_KEYS):
                if key not in leaf:
                    errors.append(
                        "version %s %s/%s: missing key %r"
                        % (version, arch, plat, key)
                    )
            target = _target_for(arch, plat)
            if target is None:
                errors.append(
                    "version %s: unknown arch/os %s/%s" % (version, arch, plat)
                )
                continue
            expected_subdir = _top_name(version, target)
            if leaf.get("dlSubdir") != expected_subdir:
                errors.append(
                    "version %s %s/%s: dlSubdir %r is not %r"
                    % (
                        version,
                        arch,
                        plat,
                        leaf.get("dlSubdir"),
                        expected_subdir,
                    )
                )
            uri = leaf.get("dlUri")
            if isinstance(uri, str):
                errors.extend(
                    _check_url(
                        uri, "version %s %s/%s dlUri" % (version, arch, plat)
                    )
                )
                if uri.split("?", 1)[0].split("#", 1)[0].split("/")[-1] != (
                    archive_name(version, target)
                ):
                    errors.append(
                        "version %s %s/%s: dlUri does not name %r"
                        % (version, arch, plat, archive_name(version, target))
                    )
            digest = leaf.get("dlHash")
            if not isinstance(digest, str) or not HEX64_RE.match(digest):
                errors.append(
                    "version %s %s/%s: dlHash is not a SHA-256 hex digest"
                    % (version, arch, plat)
                )
                continue
            archive = dist_dir / archive_name(version, target)
            if not archive.is_file():
                errors.append(
                    "version %s %s/%s: missing archive %s"
                    % (version, arch, plat, archive.name)
                )
                continue
            actual = sha256_of(archive)
            if actual != digest:
                errors.append(
                    "version %s %s/%s: dlHash mismatch for %s"
                    % (version, arch, plat, archive.name)
                )
            for problem in verify_archive(archive, target):
                errors.append(
                    "version %s %s/%s: archive %s"
                    % (version, arch, plat, problem)
                )
    for pair in sorted(REQUIRED_ARCH_OS - found):
        errors.append(
            "version %s: missing platform entry %s/%s" % (version, pair[0], pair[1])
        )
    for pair in sorted(found - REQUIRED_ARCH_OS):
        errors.append(
            "version %s: unexpected platform entry %s/%s"
            % (version, pair[0], pair[1])
        )
    return errors


def _target_for(arch: str, plat: str) -> str | None:
    for target, entry_arch, entry_plat in PLATFORMS:
        if (entry_arch, entry_plat) == (arch, plat):
            return target
    return None


def _duplicate_versions(text: str) -> list:
    """Detect repeated version headers (mapping keys YAML would merge)."""
    # See Note [ghcup channel schema]: PyYAML-style loaders silently keep
    # the last duplicate key, so duplicates are detected textually here.
    errors: list = []
    seen: dict = {}
    for lineno, raw in enumerate(text.splitlines(), 1):
        match = _VERSION_HEADER_RE.match(raw)
        if match is not None:
            key = match.group(1)
            if key in seen:
                errors.append(
                    "line %d: duplicate version entry %r (first at line %d)"
                    % (lineno, key, seen[key])
                )
            else:
                seen[key] = lineno
    return errors


def build_entry(version: str, base_url: str, dist_dir: Path) -> tuple:
    """Collect one version entry from on-disk archives; fail closed."""
    errors: list = []
    errors.extend(_check_version(version))
    base = base_url.rstrip("/")
    errors.extend(_check_url(base + "/", "base-url"))
    if errors:
        return None, errors
    vi_arch: dict = {}
    for target, arch, plat in PLATFORMS:
        archive = dist_dir / archive_name(version, target)
        if target not in _TARGET_SET:
            errors.append("missing target triple: %s" % target)
            continue
        if not archive.is_file():
            errors.append("missing archive: %s" % archive.name)
            continue
        for problem in verify_archive(archive, target):
            errors.append("archive %s" % problem)
        digest = sha256_of(archive)
        vi_arch.setdefault(arch, {})[plat] = {
            "dlUri": "%s/%s" % (base, archive.name),
            "dlSubdir": _top_name(version, target),
            "dlHash": digest,
        }
    if errors:
        return None, errors
    entry = {
        "viTags": ["Latest"],
        "viChangeLog": "%s/%s/CHANGELOG.md" % (base, _top_name(version, "src")),
        "viSource": "%s/%s-src.tar.gz" % (base, _top_name(version, "src")),
        "toolRequirements": {
            "Darwin": [],
            "Linux": ["curl", "xz"],
            "Windows": [],
        },
        "viArch": vi_arch,
    }
    return entry, []


def parse_args(argv=None):
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--version", default=None)
    parser.add_argument("--dist-dir", default="dist")
    parser.add_argument("--base-url", default=DEFAULT_BASE_URL)
    parser.add_argument("--output", default=None)
    parser.add_argument("--input", default=None)
    parser.add_argument("--verify", action="store_true")
    parser.add_argument("--force", action="store_true")
    return parser.parse_args(argv)


def main(argv=None) -> int:
    args = parse_args(argv)
    dist_dir = Path(args.dist_dir)
    if args.verify:
        if not args.input:
            print("error: --verify requires --input", file=sys.stderr)
            return 2
        channel = Path(args.input)
        if not channel.is_file():
            print("error: channel not found: %s" % channel, file=sys.stderr)
            return 1
        text = channel.read_text(encoding="utf-8")
        doc, errors = parse_channel_yaml(text)
        errors.extend(_duplicate_versions(text))
        if not errors:
            errors.extend(verify_channel_doc(doc, dist_dir))
        for error in errors:
            print("channel-verify: %s" % error, file=sys.stderr)
        if errors:
            return 1
        print("channel-verify: %s OK" % channel)
        return 0
    if not args.version:
        print("error: generation requires --version", file=sys.stderr)
        return 2
    if not args.output:
        print("error: generation requires --output", file=sys.stderr)
        return 2
    errors = _check_version(args.version)
    if errors:
        for error in errors:
            print("channel: %s" % error, file=sys.stderr)
        return 2
    output = Path(args.output)
    if output.exists() and not args.force:
        print(
            "error: refusing to overwrite %s (duplicate version risk; "
            "pass --force to regenerate)" % output,
            file=sys.stderr,
        )
        return 1
    entry, errors = build_entry(args.version, args.base_url, dist_dir)
    if entry is None:
        for error in errors:
            print("channel: %s" % error, file=sys.stderr)
        return 1
    text = emit_channel({args.version: entry})
    doc, parse_errors = parse_channel_yaml(text)
    round_trip = parse_errors + _duplicate_versions(text)
    if not round_trip:
        round_trip = verify_channel_doc(doc, dist_dir)
    if round_trip:
        for error in round_trip:
            print("channel: self-check %s" % error, file=sys.stderr)
        return 1
    output.parent.mkdir(parents=True, exist_ok=True)
    output.write_text(text, encoding="utf-8")
    print("channel: %s (%s)" % (output, args.version))
    return 0


if __name__ == "__main__":
    sys.exit(main())
