<!-- SPDX-License-Identifier: Apache-2.0 -->
# Goal 0006 — acceptance status (stub)

**Status:** in progress. This file will become authoritative for Goal 0006
acceptance evidence as the lazy/application corpus and gates land.

## Corpus seed (2026-09-18 / 2026-09-19)

Four programs moved from Goal 0005 N01 (freeze §14 Revision 3) into
`oracle/0006/corpus/` as category `L01` (lazy thunk/CAF), and four from
Goal 0005 N02 (freeze §14 Revision 4) as category `L02` (PAP / function
value / unknown apply):

| Program | Category | ARGS | expected (`-O0` / `-O1`) |
|---|---|---|---|
| N01Caf | L01 | 7 | 25 |
| N01LazyArgs | L01 | 7 | 16 |
| N01LazyField | L01 | 7 | 12 |
| N01Stream | L01 | 7 | 9 |
| N02Partial | L02 | 7 | 32 |
| N02Lambda | L02 | 7 | 15 |
| N02Stored | L02 | 7 | 8 |
| N02RecursiveApply | L02 | 7 | 21 |

Native outputs were captured with `scripts/goal0006_expected.py --write` from
the pinned oracle `ghc`.
