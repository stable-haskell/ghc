<!-- SPDX-License-Identifier: Apache-2.0 -->
# H13 — R3.5's newest surface was fixtured for one of `LEAKY`'s six arms

Reported by review 983's validator reviewer; **verified here** in an isolated
mirror.

## The gap

`LEAKY` is a six-arm alternation. The magic-line scan added for review 928's L3
is exercised by one test, and that test uses a **slash path** — one arm.

Reinstating AC10 round 5's M4 defect on this surface:

```python
-    if LEAKY.search(b.magic):
+    if "/" in b.magic:
```

**Survives the entire adapter suite.** These six magic values are all caught by
the full pattern and all leak through the mutant unreported:

```
C:\build\GHC-JVM-ADAPTER-BUNDLE-v0
..\..\GHC-JVM-ADAPTER-BUNDLE-v0
GHC-JVM-ADAPTER-BUNDLE-v0 pid=4321
GHC-JVM-ADAPTER-BUNDLE-v0 worker pid 4321
GHC-JVM-ADAPTER-BUNDLE-v0 hostname=buildbox
GHC-JVM-ADAPTER-BUNDLE-v0 2026-09-06T10:22:
```

The repo already carries `test_bundle.test_leak_detects_every_arm_it_claims_to`
for the adapter-side surface, written for exactly this class after "the only
adapter-side test used a slash path, exercising one arm of five". The fifth
surface arrived with one arm and no arm-count guard of its own.

## Fixed

`test_R3_5s_magic_scan_exercises_EVERY_leak_arm` drives one fixture per arm
through the magic surface. It also asserts each fixture actually matches
`LEAKY` — a fixture that matches nothing cannot be exercising an arm — and that
`LEAKY` still has at least as many arms as the table enumerates, so the table
cannot silently stop covering the pattern.

```
magic scan narrowed to one arm  ->  FAILED on 5 of 6 arms
full scan restored              ->  OK
```

## A hidden prerequisite, found while fixing it

Running `python3 -m unittest test_validate` **alone** errored on three tests,
two of them added by me earlier today: they `import refuse`, which lives in
`patches/ghc/adapter/`, and only worked because `make adapter-tests` runs the
suites in one process where another module had already put that directory on
`sys.path`.

A test that passes only when something else ran first is a test with a hidden
prerequisite. `setUpModule` now adds the path itself, and the standalone run is
green.
