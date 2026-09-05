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
  0  observations differ as required / every --count needle meets --min-count
  2  fail-closed (no difference, missing header, empty, wrong oracle, count < min)
  1  usage

Count mode (Goal 0002 corpus) reuses load_text / header fail-closed. It does
not replace compare mode. Needles are passed as --needle NAME=TEXT.
"""
from __future__ import annotations

import argparse
import hashlib
import re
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

#: A top-level binding: a name at column 0, optionally carrying `[Occ=...]`,
#: whose type follows on the same or the next line.
TOPLEVEL_BINDER = re.compile(
    r"^([A-Za-z$][A-Za-z0-9_.$']*)(?:\s*\[[^\]]*\])?\s*(?:::|\n\s*::)", re.M)


def stg_body(text: str, header: str) -> str:
    """The dump text from its banner line onward, fail-closed.

    2026-09-06 eighth AC10 review, finding 5. Three consumers disagreed about
    where a dump begins: `refuse.classify_module` and `bundle.body_digest`
    sliced at `text.index(header)` while `identity` read the whole file. STG
    placed BEFORE the banner was therefore invisible to the classifier and the
    digest but still satisfied export-presence. Demonstrated: a
    `unpackClosure#` binding prepended to C1Prim-stg.txt gave ACCEPT and a
    bundle byte-identical to the baseline.

    Slicing silently is not enough -- it drops whatever is there. Anything
    other than whitespace before the banner means the file is not the dump it
    claims to be, and is refused. GHC writes the banner first; the committed
    corpus has only a blank line ahead of it.

    2026-09-06 tenth AC10 review, finding 3. This strictness is real and can
    bite: `--make` writes "[1 of 1] Compiling ..." and `-ddump-timings` writes
    timing lines to STDOUT ahead of the banner, so a dump produced that way is
    refused here. The corpus rules use `-c` and now pass `-v0`, so no committed
    artifact is affected -- but if you meet "N bytes before the banner" while
    regenerating a dump by hand, that stdout prefix is why.
    """
    m = re.search(r"^=+ *" + re.escape(header) + r" *=+$", text, re.M)
    if m is None:
        raise ValueError(f"FAIL-CLOSED: no banner line for {header!r}")
    prefix = text[: m.start()]
    if prefix.strip():
        raise ValueError(
            f"FAIL-CLOSED: {len(prefix.strip())} bytes before the {header!r} "
            f"banner; a dump must begin with its banner")
    return text[m.start():]


def binders(text: str) -> list[str]:
    return TOPLEVEL_BINDER.findall(text)


PRE_HEADER = "Initial STG:"
POST_UNARISED_HEADER = "Unarised STG:"
POST_FINAL_HEADER = "Final STG:"
#: 2026-09-06 fourth AC10 review, finding 3. GHC-JVM-ADAPTER-STG: was absent,
#: so the AC7 non-invasiveness check could not see the one regression it
#: exists to catch: the hook becoming default-on, which is one character in
#: enabledIfVerbose. Verified against the real compiler -- a file holding 1225
#: bytes of post-stg2stg adapter STG passed with dump_headers=[].
ADAPTER_HEADER = "GHC-JVM-ADAPTER-STG:"
DUMP_HEADERS = (
    PRE_HEADER, POST_UNARISED_HEADER, POST_FINAL_HEADER, ADAPTER_HEADER)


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


# The slice-1 fixture's own binder, used by the built-in selftest fixtures.
SELFTEST_WITNESS = "Sentinel.swapTup"


def compare(
    pre_path: Path,
    post_path: Path,
    pre_header: str,
    post_header: str,
    witness: str,
) -> tuple[int, str]:
    """`witness` is a binder the compiled module defines that unarise does NOT
    remove. It is REQUIRED in both dumps: without it an empty file under the
    right header satisfies "the needles are absent from POST", which is not a
    demonstration. Each caller passes its own, because this comparator is
    shared between the slice-1 sentinel and the Goal 0002 corpus."""
    pre = load_text(pre_path)
    post = load_text(post_path)
    if pre is None or post is None:
        return 2, "missing-dump"
    reasons: list[str] = []
    if pre_header not in pre:
        reasons.append(f"PRE missing header {pre_header!r}")
    if post_header not in post:
        reasons.append(f"POST missing header {post_header!r}")
    # 2026-09-05 review finding 6. The PASS condition required only that the
    # needles be ABSENT from POST, which an EMPTY post satisfies trivially: a
    # file containing nothing but the header passed, as did unrelated content
    # under that header. `post=0` then established only a lower bound
    # ("at or after unarise") rather than a demonstration.
    #
    # POST must therefore prove it is this module's STG. WITNESS is a binder
    # the module defines and unarise does NOT remove, so its absence means the
    # dump is empty, truncated, or from somewhere else -- never that
    # unarisation worked.
    # 2026-09-06 AC10 review, F6. These were substring tests, so the bar was
    # "the witness name appears somewhere" -- about 31 bytes. A two-line POST
    # holding the header and the bare name passed, as did a POST that merely
    # MENTIONED the witness in prose. The witness must be BOUND: a dump that
    # does not define this module's bindings is not this module's STG.
    pre_binders = binders(pre)
    post_binders = binders(post)
    if witness not in post_binders:
        reasons.append(
            f"POST does not BIND witness {witness!r}; an empty, truncated or "
            f"foreign dump cannot be read as 'unarise removed the needles'")
    if witness not in pre_binders:
        reasons.append(f"PRE does not BIND witness {witness!r}")
    # Unarise rewrites binders and arguments; it does not drop top-level
    # bindings. Measured on the pinned sentinel: pre=7, post=7.
    if post_binders and pre_binders and len(post_binders) < len(pre_binders):
        reasons.append(
            f"POST has fewer top-level binders than PRE "
            f"({len(post_binders)} < {len(pre_binders)}); unarise does not "
            f"remove top-level bindings, so this dump is truncated")
    pre_counts = count_needles(pre)
    post_counts = count_needles(post)
    print(f"pre={pre_path}")
    print(f"post={post_path}")
    print(f"pre_header={pre_header!r} present={pre_header in pre}")
    print(f"post_header={post_header!r} present={post_header in post}")
    # Printed so the recorded artifact SHOWS the witness check ran. Without
    # this the artifact was byte-identical to a run predating the check.
    print(f"witness={witness!r} bound_pre={witness in pre_binders} "
          f"bound_post={witness in post_binders}")
    print(f"binders pre={len(pre_binders)} post={len(post_binders)}")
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


def check_disabled(
    path: Path,
    exit_file: Path | None = None,
    products: list[Path] | None = None,
    source: Path | None = None,
) -> int:
    """The disabled path emitted no STG dump AND a compile actually happened.

    2026-09-06 second AC10 review, H2. This asserted only the ABSENCE of dump
    headers in `path`. An ordinary compile with no dump flags legitimately
    writes nothing, so `disabled.txt` is 0 bytes -- and the check therefore
    passed on an empty file, on a missing compile, and on
    'hello world, nothing to do with ghc'. Verified: exit 0 for all three.
    Nothing in it established that a compiler had ever run, which is the
    "control that fires without measuring" pattern this repository keeps
    hitting.

    Absence of evidence needs evidence of presence beside it, so the recorded
    compiler exit code and the build products it must have written are now
    REQUIRED inputs, not optional garnish.
    """
    text = load_text(path)
    if text is None:
        return 2
    if exit_file is None or products is None:
        print(
            "FAIL-CLOSED: --disabled needs --disabled-exit and --disabled-product; "
            "an empty dump alone cannot show a compile ran",
            file=sys.stderr,
        )
        return 2
    recorded = load_text(exit_file)
    if recorded is None or recorded.strip() != "0":
        print(
            f"FAIL-CLOSED: recorded compiler exit {recorded!r} from {exit_file} "
            "is not 0; the disabled compile did not succeed",
            file=sys.stderr,
        )
        return 2
    missing = [str(q) for q in products if not q.is_file()]
    if missing:
        print(
            f"FAIL-CLOSED: disabled compile produced no {missing}; "
            "an empty dump with no build product is not a compile",
            file=sys.stderr,
        )
        return 2
    # 2026-09-06 third AC10 review, R4. Existence alone was "two files exist
    # somewhere": a product stamped 1970 beside a fresh exit file passed.
    #
    # The review proposed product mtime >= exit mtime. That is INVERTED and
    # fails on real data: measured on the pinned sentinel, the exit file is
    # written LAST (19:09:41.707) after Sentinel.o (.662), because the exit
    # code is recorded once the compile returns.
    #
    # The rule used instead is structural in both directions: a product may
    # not predate the SOURCE it was compiled from, and may not postdate the
    # recorded exit, since it is written before the run finishes.
    #
    # LIMIT, stated rather than implied: this does not prove a product came
    # from THIS run. It rules out a stale or fabricated artifact, which is
    # what the finding was about.
    run_mtime = exit_file.stat().st_mtime
    bad: list[str] = []
    for q in products:
        qm = q.stat().st_mtime
        if source is not None and qm < source.stat().st_mtime:
            bad.append(f"{q.name}(predates source)")
        elif qm > run_mtime:
            bad.append(f"{q.name}(postdates recorded exit)")
    if bad:
        print(
            f"FAIL-CLOSED: build products inconsistent with the recorded run: "
            f"{bad}; existence alone is not evidence a compile produced them",
            file=sys.stderr,
        )
        return 2
    hits = [h for h in DUMP_HEADERS if h in text]
    print(f"disabled={path} bytes={len(text.encode('utf-8'))} dump_headers={hits}")
    print(f"compiler_exit={recorded.strip()} products="
          f"{[q.name for q in products]} all_present=True")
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
        got, _ = compare(a, b, ph, oh, SELFTEST_WITNESS)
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
        got, _ = compare(empty, post_path, PRE_HEADER,
                         POST_UNARISED_HEADER, SELFTEST_WITNESS)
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


def parse_needle(spec: str) -> tuple[str, str]:
    if "=" not in spec:
        raise ValueError(f"needle must be NAME=TEXT, got {spec!r}")
    name, text = spec.split("=", 1)
    if not name or not text:
        raise ValueError(f"needle must be NAME=TEXT, got {spec!r}")
    return name, text


def count_dump(
    path: Path,
    header: str,
    needles: list[tuple[str, str]],
    min_count: int,
) -> int:
    """Fail-closed header + substring counts. Used by the corpus gate."""
    text = load_text(path)
    if text is None:
        return 2
    reasons: list[str] = []
    present = header in text
    print(f"dump={path}")
    print(f"header={header!r} present={present}")
    if not present:
        reasons.append(f"dump missing header {header!r}")
    if not needles:
        reasons.append("no --needle given")
    for name, needle in needles:
        n = text.count(needle)
        print(f"needle {name} {needle!r} count={n}")
        if n < min_count:
            reasons.append(
                f"{name} {needle!r} count={n} < min={min_count}"
            )
    if reasons:
        for r in reasons:
            print(f"FAIL-CLOSED: {r}", file=sys.stderr)
        return 2
    print("PASS: header present and every needle meets min count")
    return 0


def selftest_count() -> int:
    """Count-mode controls must fire for the documented reason."""
    import tempfile

    failed = 0

    def banner(msg: str) -> None:
        print(msg)
        sys.stdout.flush()
        sys.stderr.flush()

    with tempfile.TemporaryDirectory() as tmp:
        d = Path(tmp)
        good = d / "good.txt"
        good.write_text("==================== Initial STG: ====================\nInt# here\n", encoding="utf-8")
        empty = d / "empty.txt"
        empty.write_text("", encoding="utf-8")
        banner("===== selftest-count present (want 0) =====")
        got = count_dump(good, PRE_HEADER, [("INTSHARP", "Int#")], 1)
        banner(f"selftest-count present exit={got} want=0")
        if got != 0:
            failed += 1
        banner("===== selftest-count missing-needle (want 2) =====")
        got = count_dump(good, PRE_HEADER, [("ABSENT", "not-in-dump")], 1)
        banner(f"selftest-count missing-needle exit={got} want=2")
        if got != 2:
            failed += 1
        banner("===== selftest-count empty-header (want 2) =====")
        got = count_dump(empty, PRE_HEADER, [("INTSHARP", "Int#")], 1)
        banner(f"selftest-count empty-header exit={got} want=2")
        if got != 2:
            failed += 1
        banner("===== selftest-count missing-file (want 2) =====")
        got = count_dump(d / "nope.txt", PRE_HEADER, [("INTSHARP", "Int#")], 1)
        banner(f"selftest-count missing-file exit={got} want=2")
        if got != 2:
            failed += 1
    if failed:
        print(f"SELFTEST-COUNT FAILED ({failed} controls)", file=sys.stderr)
        return 2
    banner("SELFTEST-COUNT PASS: present needle 0; missing needle/header/file 2")
    return 0


def main(argv: list[str]) -> int:
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument("--verify-oracle", type=Path, metavar="GHC")
    p.add_argument("--compare", nargs=2, metavar=("PRE", "POST"), type=Path)
    p.add_argument("--pre-header", default=PRE_HEADER)
    p.add_argument("--post-header", default=POST_UNARISED_HEADER)
    p.add_argument("--witness", default="",
                   help="binder the module defines that unarise does NOT "
                        "remove; required by --compare so an empty POST "
                        "cannot pass trivially")
    p.add_argument("--disabled", type=Path)
    p.add_argument("--disabled-exit", type=Path, default=None,
                   help="file holding the disabled compile's recorded exit code")
    p.add_argument("--disabled-product", type=Path, action="append", default=None,
                   help="artifact the disabled compile must have written (repeatable)")
    p.add_argument("--disabled-source", type=Path, default=None,
                   help="source file the products must not predate")
    p.add_argument("--selftest", nargs=2, metavar=("PRE", "POST"), type=Path)
    p.add_argument("--count", type=Path, metavar="DUMP")
    p.add_argument("--header", default=PRE_HEADER)
    p.add_argument(
        "--needle",
        action="append",
        default=[],
        metavar="NAME=TEXT",
        help="repeatable corpus needle NAME=TEXT (count mode)",
    )
    p.add_argument("--min-count", type=int, default=1)
    p.add_argument("--selftest-count", action="store_true")
    args = p.parse_args(argv)
    if args.verify_oracle is not None:
        return verify_oracle(args.verify_oracle)
    if args.disabled is not None:
        return check_disabled(args.disabled, args.disabled_exit,
                              args.disabled_product, args.disabled_source)
    if args.selftest is not None:
        return selftest(args.selftest[0], args.selftest[1])
    if args.selftest_count:
        return selftest_count()
    if args.count is not None:
        try:
            needles = [parse_needle(s) for s in args.needle]
        except ValueError as exc:
            print(f"usage: {exc}", file=sys.stderr)
            return 1
        return count_dump(args.count, args.header, needles, args.min_count)
    if args.compare is not None:
        if not args.witness:
            print("usage: --compare requires --witness NAME (a binder the module "
                  "defines that unarise does not remove); without it an empty "
                  "POST passes trivially", file=sys.stderr)
            return 1
        code, _ = compare(
            args.compare[0], args.compare[1], args.pre_header, args.post_header,
            args.witness,
        )
        return code
    p.print_help(sys.stderr)
    return 1


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
