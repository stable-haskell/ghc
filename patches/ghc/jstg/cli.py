#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0003 AC6/AC7: the JSTG v1 tool.

    jstg validate <file>     0 valid, 2 invalid or unreadable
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
import random
import sys
from dataclasses import dataclass
from pathlib import Path

import canonical
import features
import validate as validate_mod


@dataclass(frozen=True)
class FuzzResult:
    cases: int
    crashes: int
    bound: str
    first_crash: str = ""


def _diag_name(p: Path) -> str:
    """A file's basename. Never its directory: see AC6."""
    return p.name


def cmd_validate(path: Path) -> int:
    name = _diag_name(path)
    try:
        text = path.read_text(encoding="utf-8")
    except (OSError, UnicodeDecodeError) as exc:
        # The message, not the path: OSError stringifies with the full path.
        print(f"{name}: cannot read ({exc.__class__.__name__})", file=sys.stderr)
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
    print(f"{name}: valid; {len(model.records)} records, "
          f"{len(model.headers)} headers")
    return 0


def _roundtrip(text: str) -> None:
    """The fuzz target: parse, validate, and re-write."""
    model = canonical.parse(text)
    features.check(model)
    validate_mod.validate(model)
    canonical.write(model)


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
        try:
            _target(probe)
        except (ValueError, KeyError, IndexError):
            pass                       # a refusal is the correct outcome
        except Exception as exc:       # noqa: BLE001 - a crash is the finding
            crashes += 1
            if not first:
                first = f"{exc.__class__.__name__}: {exc}"
    return FuzzResult(
        cases=cases, crashes=crashes, first_crash=first,
        bound=(f"{cases} cases, {crashes} crash(es); with 0 crashes the rate "
               f"is bounded at about 3/{cases} at 95%, which does not "
               f"establish zero"))


def main(argv: list[str] | None = None) -> int:
    p = argparse.ArgumentParser(prog="jstg")
    sub = p.add_subparsers(dest="cmd", required=True)
    v = sub.add_parser("validate"); v.add_argument("file", type=Path)
    f = sub.add_parser("fuzz"); f.add_argument("file", type=Path)
    f.add_argument("--cases", type=int, default=400)
    f.add_argument("--seed", type=int, default=20260906)
    a = p.parse_args(argv)

    if a.cmd == "validate":
        return cmd_validate(a.file)
    name = _diag_name(a.file)
    try:
        text = a.file.read_text(encoding="utf-8")
    except (OSError, UnicodeDecodeError) as exc:
        print(f"{name}: cannot read ({exc.__class__.__name__})", file=sys.stderr)
        return 2
    r = fuzz(text, cases=a.cases, seed=a.seed)
    print(f"{name}: {r.bound}")
    if r.crashes:
        print(f"{name}: first crash {r.first_crash}", file=sys.stderr)
        return 2
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
