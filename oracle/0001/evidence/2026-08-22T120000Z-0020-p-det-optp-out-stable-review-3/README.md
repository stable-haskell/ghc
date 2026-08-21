<!-- SPDX-License-Identifier: Apache-2.0 -->
# Isolated P-DET-OPTP-OUT-STABLE review 3

Fresh read-only adversarial review at HEAD
`29390e1a8f71cbeec5d1613770a7379c1e4e070e`
(subject: Revise P-DET-OPTP-OUT-STABLE for nested primary sources.).
Isolation: Goal 0020 active, Goal 0001 blocked, AC6 checkbox empty,
`oracle/expected/0001/` absent. No nix-build, no native-ghc, no
live-recipe edit, no E6/E7, no children, no post-process, no push.
Writer `conclusion.json` booleans were not trusted. Prior reviews
6d4ecb9 (no `main`) and 6702f19 (cwd-relative `-include` for nested
primaries) are not reused as the verdict.

**VERDICT: MAY proceed for live wrap wiring of
P-DET-OPTP-OUT-STABLE.**

- `e6_may_proceed=false`
- `e7_may_proceed=false`
- `goal_0020_may_complete=false`
- `goal_0001_may_unblock=false`

A MAY here authorizes wrap-only wiring of this helper (remove DX1
fwrite, keep objdet, Python helper, no `-I.`). It does **not**
complete Goal 0020, unblock Goal 0001, start E6/E7, write
`oracle/expected/0001`, or push. This turn still does not wire and
does not native-ghc.

Coordinator independently hashed live recipe SHA-256
`13d3d587…` / `0d162fa1…` and ran
`python3 -m unittest tests.provenance.test_optp_out_stable`
(26 tests OK) before commit `29390e1`. Isolation source-reviewed
tests and did not re-execute clang.

## Q1–Q5

- **Q1 FACT:** Live wrap is still
  `exec "{real_ghc}" {OBJDET} {FWRITE} "$@"`. Catalog SHA-256
  `13d3d587826d0442964b547ea76d5d36bba05f37e34c33bd3def61bd562a8ee8`
  (13166 bytes). No import of the helper. `nix/native-ghc.nix`
  `0d162fa1fb2b506fdd0804feb24b4b5ab311f4c197813fad86851a7f9246bf67`
  (5636 bytes): `THREADS=1`, `Do not add E6-E7`.
- **Q2 FACT:** Helper keeps one relative hashed `-include` string,
  copies under every identified primary source dir **and cwd**,
  fail-closed source ID from pinned leftover argv, no `-I.`,
  atomic byte-identical copies, `main` does not forward original `@`.
- **Q3 FACT:** Tests cover nested `compiler/GHC/Id.hs`, two dirs,
  missing source, stdin, read-only dir, malicious suffix, concurrent
  nested copies, and a Darwin clang `-E` probe (macros expand;
  `#include "unrelated.h"` unchanged without `-I.`).
- **Q4 FACT:** fwrite still separated; 9.8.4 never wrapped; OBJDET
  remains a 9.8.4 tripwire.
- **Q5 DECISION:** MAY wire wrap-only. MUST NOT complete Goal 0020.

## Include lookup (FACT of probe design / INFERENCE of live Darwin)

Darwin clang `-include REL` is treated as cwd-relative in the
checked test (`nested_only` fails, `cwd_only` succeeds). Nested
`#include "REL"` and documented GCC `-include` use
`dirname(source)`. Both dests are required. `-I.` is still
forbidden: the probe shows it changes nested quote-include of
`unrelated.h`.

## After this review (governor only)

MAY edit `nix/cabal-e1-storedir-wrapper.py` to exec the helper
**in a later turn**. MUST NOT do that in the review commit. MUST
NOT complete Goal 0020. MUST NOT unblock Goal 0001. MUST NOT start
E6/E7. MUST NOT write `oracle/expected/0001`. MUST NOT push.

Preserve `7kfih24k`, `wbjzpip6`, `r92vgm4a`/`rxsnqlz7`,
`0qpldayc`/`llniv2pm`/`9zx9g6p3`, `1wax7zhy`/`y7gqq93d`/`d6gjiy0`.
