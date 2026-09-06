#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Canonical Goal 0002 adapter bundle (AC4). Not JSTG v1.

The bundle is a UTF-8 text serialisation of:
  * the identity set (module.occ exports and C6Xmod refs)
  * a canonical digest of each module's STG body
  * per-module ACCEPT / REFUSE records from refuse.classify_all

No absolute path, timestamp, pid, or hostname is included. Membership
and non-emptiness are asserted BEFORE hashing. Empty dump input is
non-zero. ``--disabled`` writes no bundle.

Reuses identity.extract and refuse.classify_all.
"""
from __future__ import annotations

import argparse
import hashlib
import re
import sys
from pathlib import Path

ADAPTER = Path(__file__).resolve().parent
GHC = ADAPTER.parent
sys.path.insert(0, str(GHC / "identity"))
sys.path.insert(0, str(ADAPTER))
import identity  # noqa: E402
import refuse  # noqa: E402

MAGIC = "GHC-JVM-ADAPTER-BUNDLE-v0"
KIND = "goal0002-adapter-output"
#: 2026-09-06 AC10 review, F8. This was a denylist of absolute prefixes, so a
#: RELATIVE path in the bundle was not a leak. The bundle has no legitimate use
#: for a '/', so any slash is now a leak and the absolute prefixes are kept
#: only to name the common cases in the diagnostic.
#: 2026-09-06 second AC10 review, M5. A backslash path (C:\Users\bob,
#: \\server\share) contains no '/', so the slash rule alone let it through
#: NO_LEAK. Both spellings are now caught.
LEAK = re.compile(
    # 2026-09-06 AC10 round 5, M4. Kept byte-identical with validate.LEAKY,
    # which is the point: two readers disagreeing about what a leak is would
    # let one publish what the other refuses. The Windows arm required a
    # DOUBLED backslash, so `build\out\main` passed while bundle.py printed
    # "NO_LEAK: no path/time/pid/hostname in bundle" over it.
    r"/|\\|\bpid[=:]|\bpid\s+\d|\bhostname=|"
    r"\d{4}-\d{2}-\d{2}T\d{2}:"
)
STATUS_RE = re.compile(r"^status\t([A-Za-z0-9]+)\t(ACCEPT|REFUSE)\b")


def parse_refuse_fields(msg: str) -> dict[str, str]:
    out: dict[str, str] = {}
    for part in msg.split():
        if "=" in part:
            k, v = part.split("=", 1)
            out[k] = v
    return out


def canonical_status_line(mod: str, status: str, msg: str) -> str:
    if status == "ACCEPT":
        return f"status\t{mod}\tACCEPT"
    fields = parse_refuse_fields(msg)
    bits = [f"status\t{mod}\tREFUSE"]
    for key in ("form", "reason", "source"):
        if key in fields:
            bits.append(f"{key}={fields[key]}")
    return "\t".join(bits)


#: Any absolute path, scrubbed BEFORE hashing a body. The pinned corpus dumps
#: carry none today, but a dump regenerated per build would otherwise make the
#: digest path-dependent and reintroduce exactly the defect AC4 tests for.
#:
#: KNOWN LIMITATION, 2026-09-06 (second AC10 review, M5). The {2,} keeps this
#: from matching a single-segment '/tmp', and it does not scrub a Windows path
#: or a path containing spaces. Widening it to (/[^\s/]+)+ was rejected: that
#: also matches a division primop such as '/##', which would scrub real STG
#: content out of the digest and make two different bodies hash alike -- the F2
#: defect, reintroduced through its own repair. The pinned dumps contain no '/'
#: at all (verified), so nothing is scrubbed today; LEAK is the assertion that
#: fails if a path ever reaches the bundle, and it now covers both spellings.
ABSPATH = re.compile(r"(/[A-Za-z0-9._@+-]+){2,}")


def body_digest(text: str) -> str:
    """Canonical digest of one module's STG body.

    2026-09-06 AC10 review, F2. The bundle previously carried NOTHING from the
    dumps: header, export names, refs and verdicts only. Two corpora agreeing
    on exports, refs and verdicts bundled byte-identically however much their
    STG differed, so a raw-closure primop could pass the corpus gate and leave
    the published hash untouched. F1 and F2 together are what made an accepted
    `unpackClosure#` invisible.

    Blank lines and trailing whitespace are dropped so that reflowing a dump
    does not change the digest; absolute paths are scrubbed so it stays
    canonical.
    """
    lines = [
        ABSPATH.sub("<path>", ln.rstrip())
        for ln in text.splitlines()
        if ln.strip()
    ]
    return hashlib.sha256("\n".join(lines).encode("utf-8")).hexdigest()


def build_text(corpus: Path, dumps: Path) -> str:
    exports, refs = identity.extract(corpus, dumps)
    results = refuse.classify_all(corpus, dumps)
    lines = [
        MAGIC,
        f"kind={KIND}",
        "not=jstg-v1",
        f"scheme={identity.SCHEME}",
        f"unit={identity.UNIT}",
        f"modules={','.join(identity.MODULES)}",
    ]
    for mod in identity.MODULES:
        text = refuse.observe.load_text(refuse.dump_path(dumps, mod))
        if text is None:
            raise FileNotFoundError(str(refuse.dump_path(dumps, mod)))
        # 2026-09-06 seventh AC10 review, finding 4. The dump files capture
        # stderr, so the digest covered compiler diagnostics as well as STG.
        # Latent -- every warning reproducible today lands BEFORE the banner
        # and the committed dumps have no pre-banner text -- but a digest that
        # can move because of an unrelated warning is not a digest of the STG.
        body = refuse.observe.stg_body(text, refuse.CORPUS_HEADER)
        lines.append(f"stg\t{mod}\t{body_digest(body)}")
    for e in exports:
        lines.append(f"export\t{e}")
    for src, dest in refs:
        lines.append(f"ref\t{src}\t{dest}")
    for mod, status, msg in results:
        lines.append(canonical_status_line(mod, status, msg))
    return "\n".join(lines) + "\n"


def assert_membership(text: str) -> list[str]:
    """Fail-closed predicates that MUST run before hashing."""
    reasons: list[str] = []
    if not text.strip():
        reasons.append("EMPTY_BUNDLE")
        return reasons
    if MAGIC not in text.splitlines()[0:1] and not text.startswith(MAGIC):
        reasons.append("missing magic")
    if f"modules={','.join(identity.MODULES)}" not in text:
        reasons.append("modules line missing expected seven-module set")
    by: dict[str, str] = {}
    for line in text.splitlines():
        m = STATUS_RE.match(line)
        if m:
            by[m.group(1)] = m.group(2)
    for mod in identity.MODULES:
        if mod not in by:
            reasons.append(f"missing status for {mod}")
    for mod in refuse.ACCEPT_MODULES:
        if by.get(mod) != "ACCEPT":
            reasons.append(f"{mod} not ACCEPT")
    if by.get("C7Reject") != "REFUSE":
        reasons.append("C7Reject not REFUSE")
    if "export\t" not in text:
        reasons.append("no export lines")
    return reasons


def assert_no_leak(text: str) -> list[str]:
    hits = LEAK.findall(text)
    if hits:
        return [f"LEAK {h!r}" for h in hits]
    return []


def sha256_text(text: str) -> str:
    return hashlib.sha256(text.encode("utf-8")).hexdigest()


def cmd_build(args: argparse.Namespace) -> int:
    if args.disabled:
        # 2026-09-06 AC10 review, F10. This returned here without reading
        # anything, so --disabled exited 0 even with --corpus /no/such/dir.
        # It showed that the `if args.disabled` branch was taken and nothing
        # about the exporter being non-invasive: the check could not fail.
        # The input is now validated exactly as the enabled path validates it,
        # so "no bundle written" is a statement about a REAL corpus.
        try:
            build_text(args.corpus, args.dumps)
        except (ValueError, FileNotFoundError) as exc:
            print(f"FAIL-CLOSED: {exc}", file=sys.stderr)
            return 2
        print("DISABLED: no bundle written")
        if args.out is not None and args.out.exists():
            args.out.unlink()
        return 0
    try:
        text = build_text(args.corpus, args.dumps)
    except (ValueError, FileNotFoundError) as exc:
        print(f"FAIL-CLOSED: {exc}", file=sys.stderr)
        return 2
    memb = assert_membership(text)
    if memb:
        for r in memb:
            print(f"FAIL-CLOSED: MEMBERSHIP {r}", file=sys.stderr)
        return 2
    print("MEMBERSHIP_OK: non-empty seven-module set present before hash")
    leaks = assert_no_leak(text)
    if leaks:
        for r in leaks:
            print(f"FAIL-CLOSED: {r}", file=sys.stderr)
        return 2
    print("NO_LEAK: no path/time/pid/hostname in bundle")
    digest = sha256_text(text)
    if args.out is not None:
        args.out.write_text(text, encoding="utf-8")
    sys.stdout.write(text)
    print(f"sha256={digest}")
    return 0


def cmd_empty(args: argparse.Namespace) -> int:
    dumps = args.dumps
    if dumps.is_dir() and any(
        (dumps / f"{m}-stg.txt").is_file() for m in identity.MODULES
    ):
        print("FAIL-CLOSED: empty check invoked on a non-empty dump dir", file=sys.stderr)
        return 2
    print("FAIL-CLOSED: EMPTY_INPUT: no corpus STG dumps", file=sys.stderr)
    return 2


def main(argv: list[str]) -> int:
    p = argparse.ArgumentParser(description=__doc__)
    sub = p.add_subparsers(dest="cmd", required=True)
    common = argparse.ArgumentParser(add_help=False)
    common.add_argument("--corpus", type=Path, required=True)
    common.add_argument("--dumps", type=Path, required=True)

    b = sub.add_parser("build", parents=[common])
    b.add_argument("--out", type=Path)
    b.add_argument("--disabled", action="store_true")
    b.set_defaults(func=cmd_build)

    e = sub.add_parser("empty", parents=[common])
    e.set_defaults(func=cmd_empty)

    args = p.parse_args(argv)
    return args.func(args)


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
