<!-- SPDX-License-Identifier: Apache-2.0 -->
# Isolated stage1 fwrite IfaceDynFlags review

Fresh read-only adversarial review at HEAD
`b6688223fb30bf536cd1293955f9bbeb71d86b61`
(subject: Record stage1 fwrite IfaceDynFlags probes without a live
recipe.). Isolation: Goal 0020 active, Goal 0001 blocked, AC6 checkbox
empty, `oracle/expected/0001/` absent. No nix-build, no COPY/bin/ghc,
no live-recipe edit, no children, no post-process, no push.

**VERDICT: MUST NOT complete Goal 0020.** AC6 of drv `0qpldayc`
remains failed. `e6_may_proceed` false. `e7_may_proceed` false.
`goal_0020_may_complete` false. `goal_0001_may_unblock` false.
`two_sided_ifacedynflags_diff` false. Copy SIGKILL is not AC6.
Interrupted leftovers are not a pair. Confirm no live-recipe proposal.

## Q1–Q5 (independent of writer JSON booleans)

- **Q1 FACT:** live recipe not edited. `nix/native-ghc.nix` still has
  `Do not add E6-E7` and `THREADS=1` / `enableParallelBuilding = false`.
  Catalog SHA-256 `0d162fa1fb2b506fdd0804feb24b4b5ab311f4c197813fad86851a7f9246bf67`.
  Wrapper `c56eb455a930f394f0abc8075c9535bddf2cb1c16560110ecc36ea57cb0c0131`.
- **Q2 FACT:** copy `compile.json` `rc` -9 `signal` 9; Dummy.hi absent;
  `compile.stdout.txt` / `compile.stderr.txt` empty. orig `compile.json`
  `rc` 0; `Dummy.hi.iface.txt` present. `argv[1:]` equal, `env_sha256`
  equal. Stage2 check compiler not in argv. Checkout orig `Dummy.hi`
  binary is gitignored (`*.hi`).
- **Q3 FACT:** orig `Dummy.hi.iface.txt` flags
  `25e3214229b542e9edb28f95b38334a8`, src
  `a0ab9e4268aa5e2cdb9ebff5488d04c5`, signature
  `(00000000000000000000000000000000) []`, no `no detailed info`.
- **Q4 FACT:** raw orig/copy `info.txt` have 95 keys and 3 value diffs:
  `unlit command`, `LibDir`, `Global Package DB`. settings files equal.
  Haskell CPP flags strings equal.
- **Q5 DECISION:** confirm no live-recipe proposal.
  `two_sided_ifacedynflags_diff` false. MUST NOT complete 0020.

Tests cover + orig fwrite fingerprint0, + argv rest equal, − copy
SIGKILL, − live recipe. No LLM authorship.

Preserve `7kfih24k`, `wbjzpip6`, `r92vgm4a`/`rxsnqlz7`,
`0qpldayc`/`9zx9g6p3`.
