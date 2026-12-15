<!-- SPDX-License-Identifier: Apache-2.0 -->
# ADR 0034 — Separate ghc-ng artifact expectations from upstream Pixel results

**Accepted on 2026-12-14 by project direction.**

## Context

The pinned GHC testsuite measures native build products. For example,
`size_hello_obj` requests the byte size of a native object. A JVM compilation
unit contains class files and checked link records in a JAR. Measuring the
host compiler's object, library directory or shared library would attribute
the wrong bytes to the JVM target.

## Decision

Keep the upstream source, recipes, expected output, normalizers and thresholds
unchanged. Record results from the upstream runner verbatim. Keep every stock
ID in the comparison, including missing results and failures. The overlay
adds an explanation and a separate ghc-ng contract for the artifact part of
an exact case. It grants no pass, changes no denominator and cannot classify
a compiler, Haskell, RTS or CLI failure as expected.

The initial overlay in `docs/testing/ghc-ng-expectations.json` covers the
pinned GHC 9.14 normal way for `temurin-jar` and `graal-jar`. It names
70 IDs from `testsuite/tests/perf/size/all.T`. Apply it only to a matching
catalog, target and way. A malformed or stale mapping is an error. An absent
result remains absent. The matrix command reads the original run without
writing back to the evidence store.

| Native measurement | Separate ghc-ng contract |
| --- | --- |
| Object file | The compiler emits a module JAR containing JVM bytecode and a matching versioned link manifest. |
| Executable, including compressed measurements | The same source builds an executable JAR. Verify its classes and run it with exact output. Compression must preserve the JAR bytes. |
| Installed package directory or shared library | Account for the requested unit's class files and link records in the target archive. A missing unit is unverified. Never substitute the host package database. |
| Compiler library directory | Check the installed target boot archive and its class and link pairs. Keep host compiler resources separate. |

Run the paired tests in `tests/foundation/test_ghc_ng_artifact_contract_triad.py`
and `tests/foundation/test_ghc_ng_expectations_triad.py`. A report listing a
contract is not evidence that it passed. A contract claim must identify the
exact artifact and target tested. An artifact check alone cannot establish
an upstream size threshold or package completeness.

## Future entries

An intentional change to `.pkg-cas`, an interface format or another artifact
requires the exact affected assertion, target and way, an ADR decision and a
matching contract test. Do not exempt a suite, package, path prefix, filename
pattern or error message. In particular, a missing `.hi`, incorrect
`--show-iface` output, broken cache invalidation and unsupported flags remain
ordinary defects. There are no such exemptions in this revision.

## Audit of intentional divergences (2026-12-15)

Cross-checked `pixel-out/temurin-jar/junit.xml` against
`docs/testing/testsuite-catalog.json`. Every intentional native-vs-JAR
divergence is one of the 70 exact `perf/size` IDs: the `*_dir`/`libdir`
failures are the harness refusing host `ghc-pkg` native-dir measurement
("unobservable target size … refusing before host ghc-pkg lookup"),
`size_hello_obj` cannot stat a native `.o`, and the `*_gzip` cases gzip a
native binary. The `*_so` IDs are absent from that JUnit run and stay
absent (`upstream: null`), never invented. `size_hello_artifact` and
`size_hello_unicode` pass upstream yet remain listed, because listing
grants no pass. Explicitly not covered: `lib/base:executablePath`
(`compile_and_run` stdout/path semantics are RTS behaviour, an ordinary
defect until proven purely artifactual) and every `driver:*` ID (no
`driver/libdir` exists in the catalog; `perf/size:libdir` is the only
`libdir` ID). No other catalog ID inspects a native object, shared
library, host native package dir, or native-binary gzip size.
