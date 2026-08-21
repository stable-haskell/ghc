<!-- SPDX-License-Identifier: Apache-2.0 -->
# Isolated stage1 codesign forensic re-sign review

Fresh read-only adversarial review at HEAD
`e27c8247c1383d1dd2514427139c8b85430e6b5d`
(subject: Record stage1 copy SIGKILL as invalid codesign; forensic
re-sign only.). Isolation: Goal 0020 active, Goal 0001 blocked, AC6
checkbox empty, `oracle/expected/0001/` absent. No nix-build, no
COPY/bin/ghc, no live-recipe edit, no children, no post-process, no
push, no modify of `.cache/forensics/9zx9g6p3…`.

**VERDICT: MUST NOT complete Goal 0020.** AC6 of drv `0qpldayc`
remains failed. `e6_may_proceed` false. `e7_may_proceed` false.
`goal_0020_may_complete` false. `goal_0001_may_unblock` false.
Re-sign is forensic enablement, not a recipe. Stage1 identity does
not explain E5 flags. Confirm no live-recipe proposal. Do not add
`codesign` to the Nix recipe from this slice.

## Q1–Q5 (independent of writer JSON booleans)

- **Q1 FACT:** live recipe not edited. `nix/native-ghc.nix` still has
  `Do not add E6-E7` and `THREADS=1` / `enableParallelBuilding = false`.
  No `codesign` under `nix/`. Catalog SHA-256
  `0d162fa1fb2b506fdd0804feb24b4b5ab311f4c197813fad86851a7f9246bf67`.
  Wrapper `c56eb455a930f394f0abc8075c9535bddf2cb1c16560110ecc36ea57cb0c0131`.
- **Q2 FACT:** killed process is copy stage1 `ghc`. IPS extract:
  `SIGKILL (Code Signature Invalid)`, `CODESIGNING` / `Invalid Page`,
  parent `Python`, `procName` `ghc`. `codesign.json` copy `ghc`
  `invalid_signature` true; copy `unlit` valid.
- **Q3 FACT:** original copy `ghc` SHA-256 still
  `f1c6474fabb90eb4ddf4fe98afa01fc09b7bd8c8e87711778f92d17ffcfa567d`
  after resign (`duplicate/hashes.json` before/after/after_resign equal).
  Resign command is `codesign --force --sign -` on
  `dup-stage1-resign-9zx9g6p3` only.
- **Q4 FACT:** orig and repaired-copy `Dummy.hi.iface.txt` dumps equal
  (90 lines). flags `75f4fa6257601e31c86d08729aa96f93`, signature
  `(00000000000000000000000000000000) []`, src
  `a0ab9e4268aa5e2cdb9ebff5488d04c5`. `argv[1:]` equal. Catalog Dummy.hi
  SHA-256 both
  `3f1508ecd3a37ae0495052b71bcc8ebe849cd248533802e911ede376d6950605`
  (binaries gitignored; dumps independently read).
- **Q5 DECISION:** confirm no live-recipe. Stage1 identity does not
  explain E5 flags. MUST NOT complete 0020. Do not add codesign to
  Nix. `e6_may_proceed=false` `e7_may_proceed=false`.

Tests cover + Dummy/Empty iface equal fingerprint0, + argv rest equal,
− live recipe, − no codesign recipe. No LLM authorship.

Preserve `7kfih24k`, `wbjzpip6`, `r92vgm4a`/`rxsnqlz7`,
`0qpldayc`/`9zx9g6p3`.
