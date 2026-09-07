<!-- SPDX-License-Identifier: Apache-2.0 -->
# AC2 — the determinism instrument, put under control

Governor measurement, 2026-09-07, at commit `0a7f68a6`. Run in an isolated
`git clone --local --no-hardlinks` mirror under the session scratchpad with
`PYTHONDONTWRITEBYTECODE=1`. The main checkout was verified clean before and
after; no mutation touched it.

`backend/tests/test_determinism.py` claimed in its docstring that its controls
had been "observed failing, then restored". A docstring standing in for a check
is this project's most frequent defect, so the claim was re-run rather than
read.

## Result

The instrument is REAL, but only a two-site control demonstrates it.

| control | site | edit verified applied | verdict |
|---|---|---|---|
| A | `emit.py:187` sort key -> `hash()` | yes (grep) | SURVIVED |
| C | `Emit.java:383` member-name sort removed | yes (absent from file) | SURVIVED |
| D | **both** sites at once | yes (both absent) | **FAILED, as required** |

Control D: `10 variations in 20 builds`, and the F3 order-independence test
also reddened. Both assertions fire. Under control D every build is 1090
bytes — a size-only comparison would have missed it entirely; the test
compares bytes, which is why it caught this.

## Why the single-site controls survive

Method order is fixed **twice, independently**: once in Python before
encoding (`emit.py:187`, sorted by member name) and once in Java before
writing (`Emit.java:383`, `Comparator.comparing(m -> m.member)`). Either
alone fully determines the order, so perturbing one leaves the property
intact. Neither site alone is a valid control.

This is not redundancy worth removing. Two independent guarantees of a
byte-level property are cheap and each is locally obvious. It is, however,
a fact a future maintainer must know before trusting a single-site mutation
result — deleting one sort would leave every test green and the property
resting on one site with no control able to see it.

## Bound

0 variations in N=20 bounds the variation rate at ~3/20. It does not
establish determinism. The dimensions varied are cwd, `TMPDIR`, and
`PYTHONHASHSEED`. Not varied, and therefore not bounded: wall-clock date,
hostname, user name, filesystem ordering, JDK build, and locale beyond
`LC_*`.

## A note on method

The first attempt at control C used an eight-space anchor where the file has
four. The `assert old in t` guard caught it and the run was discarded. Its
`rc=0` would otherwise have been read as SURVIVED — the exact false reading
that has misled this project four times.
