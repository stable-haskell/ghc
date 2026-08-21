<!-- SPDX-License-Identifier: Apache-2.0 -->
# Isolated Cabal Dummy `@rsp` argv review

Fresh read-only adversarial review at HEAD
`9b6c45a1c4a5459fff1e40c2f1eb662dec7a7806`. Isolation: Goal 0020
active, Goal 0001 blocked, AC6 checkbox empty,
`oracle/expected/0001/` absent. No nix build, no check-ghc execution,
no live-recipe edit, no children, no post-process.

**VERDICT: MUST NOT complete Goal 0020.** AC6 of drv `0qpldayc`
remains failed. `e6_may_proceed` false. `e7_may_proceed` false.
`goal_0020_may_complete` false. `goal_0001_may_unblock` false.

Q1 FACT: this slice did not edit the live recipe and did not run a
native-ghc derivation build. Q2 FACT: committed E5 rsp inventory
`n_hits==0`. Q3 FACT: raw Dummy.hi.iface.txt A/B ghc-bignum flags
`a02cd9d2…` equal; NEG `3210d97c…` differs; src `a0ab9e42…` matches
E5 Dummy. Q4 FACT: expanded compile `-I` for A/B is under
`…/stable/build/…`, NEG under `…/neg/build/…`; no `-ghcversion-file`
/ `no_uuid` on compile argv. Q5 DECISION: confirm no live-recipe
proposal (source/tmp leak via Cabal Dummy argv falsified; `--builddir`
already E2/`$out`-stable on E5).

Wrapper injects fwrite only on compile and rejects secret-like
argv/env. Check-ghc was not executed. No LLM authorship. Tests cover
+ A/B equal, − NEG flags change, − E6/E7 argv absent. Preserve
`7kfih24k`, `wbjzpip6`, `r92vgm4a`/`rxsnqlz7`, `0qpldayc`/`9zx9g6p3`.
