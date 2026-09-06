#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0003 AC6/AC7: the JSTG v1 tool.

    jstg validate <file>     0 valid, 2 invalid or unreadable
    jstg pretty <file>       human-readable view of a parsed Bundle
    jstg diff <a> <b>        semantic diff of two parsed Bundles
    jstg canonicalize <file> canonical form on stdout (parse then write)
    jstg hash <file>         sha256 of the canonical form
    jstg feature-inventory <file>  headers and required features
    jstg fuzz <file>         bounded parser/validator fuzzing

AC6 requires diagnostics to carry source, module and symbol context WITHOUT
absolute nondeterministic paths. So the input is reported by BASENAME: an
absolute path in a diagnostic is the defect Goal 0002 F8 found in the bundle
itself, where a NO_LEAK line printed over a live path.

AC7 requires fuzzing to be bounded. Every result states its case count and the
rule-of-three bound, and says in words that N clean cases do not establish
zero — because "no crashes" without a bound is the claim this project has
repeatedly had to retract.
"""
from __future__ import annotations

import argparse
import hashlib
import random
import sys
import time
from dataclasses import dataclass
from pathlib import Path

import canonical
import features
import validate as validate_mod
import view


@dataclass(frozen=True)
class FuzzResult:
    cases: int
    crashes: int
    bound: str
    first_crash: str = ""


def _diag_name(p: Path) -> str:
    """A file's basename. Never its directory: see AC6."""
    return p.name


def _read_document(path: Path) -> tuple[int, str, str]:
    """Read a document as BYTES and enforce R1.1. Returns (rc, text, name).

    AC10 round 8, L1. Every site used `path.read_text(encoding="utf-8")`, and
    Path.read_text applies universal-newline translation, so a CRLF document
    was silently normalised before any check saw it: `jstg validate` returned 0
    on a CRLF bundle and on one with no trailing newline, and `canonicalize`
    repaired both without comment. R1.1 says a document is "UTF-8 text,
    line-oriented, LF-terminated, with a trailing newline"; only the WRITER
    half was enforced.

    Reading bytes is the only way to see what the file actually contains. This
    is now the single read site, which is stronger than the three the previous
    guard counted -- one place decides UTF-8 and line discipline for every
    command.
    """
    name = _diag_name(path)
    try:
        raw = path.read_bytes()
    except OSError as exc:
        print(f"{name}: cannot read ({exc.__class__.__name__})", file=sys.stderr)
        return 2, "", name
    try:
        text = raw.decode("utf-8")
    except UnicodeDecodeError as exc:
        print(f"{name}: cannot read ({exc.__class__.__name__})", file=sys.stderr)
        return 2, "", name
    if b"\r" in raw:
        print(f"{name}: R1.1: document is not LF-terminated (carries CR)",
              file=sys.stderr)
        return 2, "", name
    if raw and not raw.endswith(b"\n"):
        print(f"{name}: R1.1: document has no trailing newline", file=sys.stderr)
        return 2, "", name
    return 0, text, name


def cmd_validate(path: Path) -> int:
    rc, text, name = _read_document(path)
    if rc != 0:
        return 2
    try:
        model = canonical.parse(text)
    except ValueError as exc:
        print(f"{name}: {exc}", file=sys.stderr)
        return 2

    verdict = features.check(model)
    if verdict.status != "ACCEPT":
        print(f"{name}: {verdict.reason}", file=sys.stderr)
        return 2

    result = validate_mod.validate(model)
    if result.errors:
        for e in result.errors:
            print(f"{name}: {e.message}", file=sys.stderr)
        return 2
    # AC10 round 10, M4. R2.5 requires a reader to NAME the `x-` keys it
    # carried, and features.check does -- Verdict.unknown_optional holds them
    # -- but this line dropped the tuple, so the surface a user reads never
    # named them. An optional field nobody is told about is indistinguishable
    # from one that was ignored, which is the case R2.5 exists to separate.
    carried = ""
    if verdict.unknown_optional:
        carried = ("; carried uninterpreted optional header(s): "
                   + ", ".join(verdict.unknown_optional))
    print(f"{name}: valid; {len(model.records)} records, "
          f"{len(model.headers)} headers{carried}")
    return 0


def _read_bundle(path: Path, *, publishes: bool = False) -> tuple[int, canonical.Bundle | None, str]:
    """Parse `path`. Returns (rc, model, basename). rc 2 on failure."""
    rc, text, name = _read_document(path)
    if rc != 0:
        return 2, None, name
    try:
        model = canonical.parse(text)
    except ValueError as exc:
        print(f"{name}: {exc}", file=sys.stderr)
        return 2, None, name
    # R1.2: a document this reader does not admit MUST be refused "without
    # further interpretation". pretty/diff/canonicalize/hash all read through
    # here and none of them admitted: `pretty` rendered a document whose magic
    # was NOT-A-JSTG-DOCUMENT at rc=0, and `diff` called it "order-only; not
    # different" from a real bundle. Admitting in the SHARED reader fixes the
    # class; cmd_validate keeps its own check because it reports differently.
    verdict = features.check(model)
    if verdict.status != "ACCEPT":
        print(f"{name}: {verdict.reason}", file=sys.stderr)
        return 2, None, name

    # AC10 round 10, HIGH 1. Admission is not validation, and these four
    # commands stopped at admission: a document `jstg validate` refuses under
    # R3.5 was re-emitted at rc 0 with ZERO bytes on stderr, and `hash`
    # published a digest of it.
    #
    # Refusing here would be a defect of its own. R1.4 and R1.5 require
    # lossless round-trip, so a reader MUST be able to canonicalize a
    # non-conforming document in order to inspect it -- that is the whole
    # point of preserving what it does not recognise. The defect is the
    # SILENCE, not the acceptance. So: rc unchanged, stdout unchanged, and the
    # verdict said out loud on stderr, where it cannot contaminate a pipe.
    # Periodic review 871, H1. The first version of this scoped the warning to
    # R3.5 for ALL FOUR readers, and so left round 10's own sentence -- "rc 0
    # with ZERO bytes on stderr, and `hash` published a digest of it" -- still
    # true for R1.x, R2.x, R3.1-R3.4, R5.1 and R5.2. A document whose only
    # defect was a bad stg digest was published in silence. That is the class
    # repaired at one instance, which is this tree's most repeated mistake.
    #
    # The R3.5-only scoping was argued from `diff`'s needs: warning on every
    # error drowns it in R3.1-R3.3 notes about a document whose only sin is
    # record order, and order is what `diff` exists to call "not different".
    # That argument is sound for `diff`, and it was never made for the two
    # commands that PUBLISH. So the scoping now follows the argument instead
    # of over-reaching it: a publishing reader says everything, a rendering or
    # comparing one says only what gets carried out into the world.
    #
    # `e.rule` rather than `message.startswith`: the spec already numbers an
    # R5.1a, so an R3.5a would silently join a prefix match.
    result = validate_mod.validate(model)
    say = result.errors if publishes else [e for e in result.errors
                                           if e.rule == "R3.5"]
    for e in say:
        print(f"{name}: WARNING: {e.message}", file=sys.stderr)
    return 0, model, name


def cmd_pretty(path: Path) -> int:
    rc, model, name = _read_bundle(path)
    if rc != 0 or model is None:
        return 2
    sys.stdout.write(view.pretty(model, name))
    return 0


def cmd_diff(path_a: Path, path_b: Path) -> int:
    rc_a, a, name_a = _read_bundle(path_a)
    if rc_a != 0 or a is None:
        return 2
    rc_b, b, name_b = _read_bundle(path_b)
    if rc_b != 0 or b is None:
        return 2
    sys.stdout.write(view.diff(a, b, name_a, name_b))
    return 0


def cmd_canonicalize(path: Path) -> int:
    # publishes: emits the document, or a digest of it. Says everything.
    rc, model, _name = _read_bundle(path, publishes=True)
    if rc != 0 or model is None:
        return 2
    sys.stdout.write(canonical.write(model))
    return 0


def cmd_hash(path: Path) -> int:
    # publishes: emits the document, or a digest of it. Says everything.
    rc, model, _name = _read_bundle(path, publishes=True)
    if rc != 0 or model is None:
        return 2
    digest = hashlib.sha256(canonical.write(model).encode("utf-8")).hexdigest()
    sys.stdout.write(digest + "\n")
    return 0


def cmd_feature_inventory(path: Path) -> int:
    rc, model, name = _read_bundle(path)
    if rc != 0 or model is None:
        return 2
    # _read_bundle admits the document (R1.2/R2.4/R2.6), so the duplicate
    # features.check that used to stand here was unreachable: mutating it away
    # broke no test, which is the signature of dead code. The admission is not
    # weakened -- test_every_interpreting_command_refuses_a_reserved_feature
    # covers this command through the shared reader.
    known: list[str] = []
    optional: list[str] = []
    required: list[str] = []
    for key, value in model.headers:
        if key in features.REQUIRE_KEYS:
            required.extend(f.strip() for f in value.split(",") if f.strip())
        elif key in features.KNOWN_HEADERS:
            known.append(f"{key}={value}")
        elif key.startswith(features.OPTIONAL_PREFIX):
            optional.append(f"{key}={value}")
    lines = [f"bundle {name}", f"known-headers {len(known)}"]
    lines.extend(f"  {h}" for h in known)
    lines.append(f"unknown-optional {len(optional)}")
    if optional:
        lines.extend(f"  {h}" for h in optional)
    else:
        lines.append("  (none)")
    lines.append(f"requires {len(required)}")
    if required:
        lines.extend(f"  {feat}" for feat in required)
    else:
        lines.append("  (none)")
    sys.stdout.write("\n".join(lines) + "\n")
    return 0


def _roundtrip(text: str) -> None:
    """The fuzz target: parse, validate, and re-write."""
    model = canonical.parse(text)
    features.check(model)
    validate_mod.validate(model)
    canonical.write(model)


#: A single case that never returns is a hang. AC7 says "no crash/hang", and
#: `fuzz` had no deadline at all: a target sleeping 30s simply did not return,
#: so the criterion's second word was unenforced. Wall-clock per case, cheap
#: and portable -- SIGALRM would not work on every platform this may run on.
FUZZ_CASE_SECONDS = 5.0


def fuzz(text: str, cases: int, seed: int, _target=_roundtrip) -> FuzzResult:
    """Bounded mutation fuzzing. Deterministic in `seed`."""
    rng = random.Random(seed)
    crashes, first = 0, ""
    for _ in range(cases):
        s = list(text)
        for _ in range(rng.randint(1, 4)):
            # Re-checked EVERY iteration, not once before the loop. A delete
            # can empty the buffer mid-mutation and randrange(0) raises -- the
            # fuzzer crashing before its target, which a 1-character input
            # found immediately.
            if not s:
                break
            i = rng.randrange(len(s))
            op = rng.random()
            if op < 0.34:
                s[i] = rng.choice("\t\n=#ABC/ ")
            elif op < 0.67:
                s.insert(i, rng.choice("\t\n=#ABC/ "))
            else:
                del s[i]
        probe = "".join(s)
        started = time.monotonic()
        try:
            _target(probe)
        except canonical.Refusal:
            pass                       # a refusal is the correct outcome
        except Exception as exc:       # noqa: BLE001 - a crash is the finding
            crashes += 1
            if not first:
                first = f"{exc.__class__.__name__}: {exc}"
        # A case that returns but took longer than the deadline is a HANG for
        # AC7's purposes, and is counted with the crashes: "no crash/hang" has
        # two words and only the first was enforced. This cannot interrupt a
        # target that never returns at all -- that is a bound, stated in
        # test_fuzz_counts_a_slow_case_as_a_finding, not a claim.
        elapsed = time.monotonic() - started
        if elapsed > FUZZ_CASE_SECONDS:
            crashes += 1
            if not first:
                first = (f"HANG: a case took {elapsed:.1f}s, over the "
                         f"{FUZZ_CASE_SECONDS}s deadline")
    return FuzzResult(
        cases=cases, crashes=crashes, first_crash=first,
        bound=(f"{cases} cases, {crashes} crash(es); with 0 crashes the rate "
               f"is bounded at about 3/{cases} at 95%, which does not "
               f"establish zero"))


def main(argv: list[str] | None = None) -> int:
    p = argparse.ArgumentParser(prog="jstg")
    sub = p.add_subparsers(dest="cmd", required=True)
    v = sub.add_parser("validate"); v.add_argument("file", type=Path)
    pr = sub.add_parser("pretty"); pr.add_argument("file", type=Path)
    d = sub.add_parser("diff")
    d.add_argument("a", type=Path)
    d.add_argument("b", type=Path)
    c = sub.add_parser("canonicalize"); c.add_argument("file", type=Path)
    h = sub.add_parser("hash"); h.add_argument("file", type=Path)
    inv = sub.add_parser("feature-inventory"); inv.add_argument("file", type=Path)
    f = sub.add_parser("fuzz"); f.add_argument("file", type=Path)
    # AC10 round 11, LOW 3. `--cases 0` printed "the rate is bounded at
    # about 3/0 at 95%" and exited 0; `--cases -5` printed "3/-5".
    # Neither is a bound, and zero cases is a claim over zero
    # observations wearing a measurement's clothes -- in the one tool
    # whose module docstring says the bound is printed BECAUSE "no
    # crashes" without a bound has repeatedly had to be retracted here.
    f.add_argument("--cases", type=int, default=400)
    f.add_argument("--seed", type=int, default=20260906)
    a = p.parse_args(argv)

    # AC10 round 11, LOW 3. `--cases 0` printed "the rate is bounded at
    # about 3/0 at 95%" and exited 0; `--cases -5` printed "3/-5".
    # Neither is a bound, and zero cases is a claim over zero
    # observations wearing a measurement's clothes -- in the one tool
    # whose docstring says the bound is printed BECAUSE "no crashes"
    # without a bound has repeatedly had to be retracted here.
    # Returned rather than raised, so it reports like every other
    # refusal in this CLI instead of as an argparse SystemExit.
    if a.cmd == "fuzz" and a.cases < 1:
        print(f"--cases must be at least 1, got {a.cases}: with "
              f"{a.cases} cases the 'about 3/N' rate bound is not a "
              "bound, and reporting one would be a claim over zero "
              "observations", file=sys.stderr)
        return 2

    if a.cmd == "validate":
        return cmd_validate(a.file)
    if a.cmd == "pretty":
        return cmd_pretty(a.file)
    if a.cmd == "diff":
        return cmd_diff(a.a, a.b)
    if a.cmd == "canonicalize":
        return cmd_canonicalize(a.file)
    if a.cmd == "hash":
        return cmd_hash(a.file)
    if a.cmd == "feature-inventory":
        return cmd_feature_inventory(a.file)
    rc, text, name = _read_document(a.file)
    if rc != 0:
        return 2
    # R1.2: the SEED document is an input like any other, and this was the one
    # command that interpreted one without admitting it -- `jstg fuzz
    # badmagic.txt` printed a bound at rc=0. The mutated PROBES are of course
    # not admitted; that is the point of fuzzing. Admission happens here, on
    # the seed, using the text already read, so no fourth read site appears.
    try:
        seed_model = canonical.parse(text)
    except canonical.Refusal as exc:
        print(f"{name}: {exc}", file=sys.stderr)
        return 2
    verdict = features.check(seed_model)
    if verdict.status != "ACCEPT":
        print(f"{name}: {verdict.reason}", file=sys.stderr)
        return 2
    r = fuzz(text, cases=a.cases, seed=a.seed)
    print(f"{name}: {r.bound}")
    if r.crashes:
        print(f"{name}: first crash {r.first_crash}", file=sys.stderr)
        return 2
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
