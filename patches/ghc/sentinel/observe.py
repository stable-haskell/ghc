#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Fail-closed pre/post-unarise STG dump observer.

Needles are STG constructs that GHC.Stg.Unarise Note [Unarisation] and
Note [Post-unarisation invariants] say the pass eliminates:

  * unboxed-sum constructors in case alternatives
  * an unboxed-tuple pattern (constructor followed by a binder, not a
    return-position application)

A dump pair PASSES only when every needle is present in PRE and absent
in POST, and both dumps carry the expected headers. Anything else is
non-zero. A null is a result: missing files or empty dumps fail closed.

Exit codes:
  0  observations differ as required
  2  fail-closed (no difference, missing header, empty, wrong oracle)
  1  usage
"""
from __future__ import annotations

import argparse
import hashlib
import sys
from pathlib import Path

ORACLE_SHA256 = "4239868a66604cbcc4ee3d7e080fbd3a26d6a2afa0a864873ee7911d4e6cb483"

# Construct needles. These are pretty-printer text of STG DataCons, not
# source Haskell. They are independent of unique-suppression except for
# TUPLE_PAT, which matches the sentinel's binder named `a`.
NEEDLES = (
    ("SUM_CON_LEFT", "(# _| #)"),
    ("SUM_CON_RIGHT", "(# |_ #)"),
    ("TUPLE_PAT", "(#,#) a"),
)

PRE_HEADER = "Initial STG:"
POST_UNARISED_HEADER = "Unarised STG:"
POST_FINAL_HEADER = "Final STG:"
DUMP_HEADERS = (PRE_HEADER, POST_UNARISED_HEADER, POST_FINAL_HEADER)


def sha256_file(path: Path) -> str:
    h = hashlib.sha256()
    with path.open("rb") as handle:
        for chunk in iter(lambda: handle.read(1024 * 1024), b""):
            h.update(chunk)
    return h.hexdigest()


def verify_oracle(ghc: Path) -> int:
    if not ghc.is_file():
        print(f"FAIL-CLOSED: oracle ghc not a file: {ghc}", file=sys.stderr)
        return 2
    digest = sha256_file(ghc)
    print(f"oracle_path={ghc}")
    print(f"oracle_sha256={digest}")
    if digest != ORACLE_SHA256:
        print(
            f"FAIL-CLOSED: oracle sha256 mismatch (want {ORACLE_SHA256})",
            file=sys.stderr,
        )
        return 2
    print("oracle_sha256=MATCH")
    return 0


def load_text(path: Path) -> str | None:
    if not path.is_file():
        print(f"FAIL-CLOSED: missing dump {path}", file=sys.stderr)
        return None
    return path.read_text(encoding="utf-8", errors="replace")


def count_needles(text: str) -> dict[str, int]:
    return {name: text.count(needle) for name, needle in NEEDLES}


def compare(
    pre_path: Path,
    post_path: Path,
    pre_header: str,
    post_header: str,
) -> tuple[int, str]:
    pre = load_text(pre_path)
    post = load_text(post_path)
    if pre is None or post is None:
        return 2, "missing-dump"
    reasons: list[str] = []
    if pre_header not in pre:
        reasons.append(f"PRE missing header {pre_header!r}")
    if post_header not in post:
        reasons.append(f"POST missing header {post_header!r}")
    pre_counts = count_needles(pre)
    post_counts = count_needles(post)
    print(f"pre={pre_path}")
    print(f"post={post_path}")
    print(f"pre_header={pre_header!r} present={pre_header in pre}")
    print(f"post_header={post_header!r} present={post_header in post}")
    for name, needle in NEEDLES:
        pc, oc = pre_counts[name], post_counts[name]
        print(f"needle {name} {needle!r} pre={pc} post={oc}")
        if pc < 1:
            reasons.append(
                f"PRE missing {name} {needle!r} (count={pc}); "
                "pre-unarise STG must still contain this construct"
            )
        if oc != 0:
            reasons.append(
                f"POST still contains {name} {needle!r} (count={oc}); "
                "unarise must eliminate this construct"
            )
    if reasons:
        for r in reasons:
            print(f"FAIL-CLOSED: {r}", file=sys.stderr)
        return 2, "no-difference-or-missing"
    print("PASS: every unarise-sensitive needle is present in PRE and absent in POST")
    return 0, "differ"


def check_disabled(path: Path) -> int:
    text = load_text(path)
    if text is None:
        return 2
    hits = [h for h in DUMP_HEADERS if h in text]
    print(f"disabled={path} bytes={len(text.encode('utf-8'))} dump_headers={hits}")
    if hits:
        print(
            f"FAIL-CLOSED: disabled-path dump still contains {hits}; "
            "ordinary compilation must not emit STG dumps",
            file=sys.stderr,
        )
        return 2
    print("PASS: disabled path emitted no STG dump header")
    return 0


def selftest(pre_path: Path, post_path: Path) -> int:
    """Every negative control must fire for the documented reason."""
    import tempfile

    pre = load_text(pre_path)
    post = load_text(post_path)
    if pre is None or post is None:
        return 2
    cases: list[tuple[str, Path, Path, str, str, int]] = [
        ("pre-vs-post", pre_path, post_path, PRE_HEADER, POST_UNARISED_HEADER, 0),
        ("pre-vs-pre", pre_path, pre_path, PRE_HEADER, POST_UNARISED_HEADER, 2),
        ("post-vs-post", post_path, post_path, PRE_HEADER, POST_UNARISED_HEADER, 2),
        ("swapped", post_path, pre_path, PRE_HEADER, POST_UNARISED_HEADER, 2),
    ]
    failed = 0

    def banner(msg: str) -> None:
        print(msg)
        sys.stdout.flush()
        sys.stderr.flush()

    for name, a, b, ph, oh, want in cases:
        banner(f"===== selftest {name} (want exit {want}) =====")
        got, _ = compare(a, b, ph, oh)
        banner(f"selftest {name} exit={got} want={want}")
        if got != want:
            print(
                f"FAIL-CLOSED: selftest {name} did not fire as required",
                file=sys.stderr,
            )
            failed += 1
    with tempfile.NamedTemporaryFile(
        mode="w", suffix=".dump", delete=False, encoding="utf-8"
    ) as handle:
        empty = Path(handle.name)
    try:
        banner("===== selftest empty-pre (want exit 2) =====")
        got, _ = compare(empty, post_path, PRE_HEADER, POST_UNARISED_HEADER)
        banner(f"selftest empty-pre exit={got} want=2")
        if got != 2:
            print("FAIL-CLOSED: empty PRE did not fail closed", file=sys.stderr)
            failed += 1
    finally:
        empty.unlink(missing_ok=True)
    if failed:
        print(f"SELFTEST FAILED ({failed} controls)", file=sys.stderr)
        return 2
    banner("SELFTEST PASS: positive pair differs; inverted/empty controls fail closed")
    return 0


def main(argv: list[str]) -> int:
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument("--verify-oracle", type=Path, metavar="GHC")
    p.add_argument("--compare", nargs=2, metavar=("PRE", "POST"), type=Path)
    p.add_argument("--pre-header", default=PRE_HEADER)
    p.add_argument("--post-header", default=POST_UNARISED_HEADER)
    p.add_argument("--disabled", type=Path)
    p.add_argument("--selftest", nargs=2, metavar=("PRE", "POST"), type=Path)
    args = p.parse_args(argv)
    if args.verify_oracle is not None:
        return verify_oracle(args.verify_oracle)
    if args.disabled is not None:
        return check_disabled(args.disabled)
    if args.selftest is not None:
        return selftest(args.selftest[0], args.selftest[1])
    if args.compare is not None:
        code, _ = compare(
            args.compare[0], args.compare[1], args.pre_header, args.post_header
        )
        return code
    p.print_help(sys.stderr)
    return 1


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
