<!-- SPDX-License-Identifier: Apache-2.0 -->
# Goal 0006 — acceptance status (stub)

**Status:** in progress. This file will become authoritative for Goal 0006
acceptance evidence as the lazy/application corpus and gates land.

## Corpus seed (2026-09-18)

Four programs moved from Goal 0005 N01 (freeze §14 Revision 3) into
`oracle/0006/corpus/` as category `L01` (lazy thunk/CAF):

| Program | ARGS | expected (`-O0` / `-O1`) |
|---|---|---|
| N01Caf | 7 | 25 |
| N01LazyArgs | 7 | 16 |
| N01LazyField | 7 | 12 |
| N01Stream | 7 | 9 |

Native outputs were captured with `scripts/goal0006_expected.py --write` from
the pinned oracle `ghc`. N02 remains a Goal 0005 negative until PAP/function-
value admission.
