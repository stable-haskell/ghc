<!-- SPDX-License-Identifier: Apache-2.0 -->
# W0.8-r2 — corpus byte-identity residual (0005..0007)

**Status:** residual recorded; gate undischarged for this tip.

## Attempted surface

| Corpus | Location | Usable as JSTG driver input? |
|---|---|---|
| Goal 0005 | `oracle/0005/corpus` | No — Haskell sources (`Main.hs`, `ARGS`, `EXPECT`), not JSTG JSON |
| Goal 0006 / 0007 | `oracle/0006`, `oracle/0007` | Same pattern where present |
| Stale capture | `.build/corpus-jstg` | Documents use pre-`interface`/`profile` key set; refused by Admission |
| Tracked fixtures | `jstg2/fixtures/pos.*.json` | Compilable positives only (reviewer: 16) |

## Independent review (A8-V1) on tip `e082e0b5`

Parent vs tip JAR `cmp` over the 16 GHC-captured positive fixtures:

- 15 JARs byte-identical, 0 diffs, 0 exit-status changes
- 1 fixture non-zero on both (pre-existing NPE — A8-13)

## W0.8-r2 honesty

This r2 tip does **not** claim whole-corpus 0005..0007 byte identity. The real
conformance driver that turns Haskell corpora into current JSTG and runs
`ghcjvm.compiler.Main --jar` is not available to this WP without the frontend
build / W0.6 runner path the freeze residual assigns to **W0.8b**.

**Owner of the full comparison:** follow-up WP **W0.8b**
(`coord/W0.8b-FOLLOWUP-CODEGEN-SPLIT.md`), gated on whole-corpus byte identity
once the conformance runner can drive the corpora.
