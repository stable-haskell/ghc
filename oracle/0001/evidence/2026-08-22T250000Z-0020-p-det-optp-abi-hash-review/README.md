**VERDICT: MAY copy proposed helper over nix/optp_out_stable.py (--abi-hash pure-mode passthrough plus ARGV_SHAPE_ON_ERROR False).**

<!-- SPDX-License-Identifier: Apache-2.0 -->

Fresh read-only adversarial + security review at HEAD
`dff5faaf5600a91edf4f4b383ccf4f7707f028de`
(subject: Propose P-DET-OPTP-ABI-HASH after jrm84gk0 --abi-hash capture.).
Isolation: Goal 0020 active, Goal 0001 blocked, AC6 checkbox empty,
`oracle/expected/0001/` absent. No nix-build, no native-ghc, no
live-recipe edit, no E6/E7, no children, no `--rebuild`, no first
realization, no post-process, no push, no git commit. Writer
`conclusion.json` booleans were not trusted.

- `e6_may_proceed=false`
- `e7_may_proceed=false`
- `goal_0020_may_complete=false`
- `goal_0001_may_unblock=false`

A MAY here authorizes **only** copying
`oracle/0001/evidence/2026-08-22T240000Z-0020-p-det-optp-abi-hash/proposed_optp_out_stable.py`
over `nix/optp_out_stable.py` (`--abi-hash` empty-leftover skip plus
`ARGV_SHAPE_ON_ERROR False`). It does **not** edit the wrap script,
add `--info` or any other mode, start E6/E7, complete Goal 0020,
unblock Goal 0001, write `oracle/expected/0001`, `--rebuild`, or push.
First realization of the **new** drv is coordinator-owned after MAY.
No `--rebuild` until that succeeds. This review does not perform the
copy and does not mark the goal accepted.

## Q1–Q5

- **Q1 FACT:** Live helper is frozen at SHA-256
  `a754952491dce1bc9c948e74fc88bba952a3c955f2cecd845f8f43f8d296e903`
  (46354 bytes, 8b07c72 argv-shape wiring) with
  `ARGV_SHAPE_ON_ERROR = True` and `QUERY_PASSTHROUGH_TOKENS` exactly
  `{--numeric-version, --print-libdir}`. Proposed helper SHA-256
  `6740cc618f201df561c3562610b689f92e1545599d556384c6b85481a0f5e57a`
  (46948 bytes) is that helper plus only `--abi-hash` skip,
  `ARGV_SHAPE_ON_ERROR False`, and comments. Wrap SHA-256
  `28800b1e835849bf50017bc0ab7bdd98bb97a0b773e8121c550373d02ec2fe39`
  (14852 bytes). `nix/native-ghc.nix` SHA-256
  `33b3e1f482e2e9bb12953707b972c7140ebcceb1b1848b2c8f30ee347ede56ae`
  (5854 bytes): `THREADS=1`, Do not add E6-E7. Wrap and nix are
  unchanged in this commit. QUERY membership is checked before
  OTHER_MODE; `--abi-hash` is in both sets in the proposed helper.
- **Q2 FACT:** 2c2ebfa8 `DoAbiHash` with empty leftovers hashes only
  `hiVersion`, never preprocesses/compiles, never emits `.hi`/`.o`,
  and never opens `-optP` files. Recorded probes A–F stdout
  `45381b12b3012c9090f28ee151e441de`, F missing macros still rc 0,
  hidir/odir empty. Mixed leftover (`Dummy.hs`/`Dummy`/`-c`/`-E`/`--info`/`-abi-hash`/`--abi-hash=Prelude`) correctly does not skip.
- **Q3 SECURITY:** Empty leftover `--abi-hash` plus `$out` `-optP`
  creates no shadows and forwards original user argv byte-for-byte
  (wrap still prepends `-fobject-determinism`). No secret/raw-argv
  logging. `ARGV_SHAPE_ON_ERROR False` is safe for the eventual AC6
  helper because jrm84gk0 already captured `modes=--abi-hash leftover=0`.
  `--info` remains excluded. No skip of mixed leftover, stdin, `-x`,
  other `--print-*`, `-E`/`-M`/`--make`/`-c`.
- **Q4 FACT:** `AbiHashPassthroughTests` and `LiveRecipeWiredTests`
  cover passthrough no-shadow, mixed Dummy.hs/Dummy transform not skip,
  `-c`/`-E`/`--info` fail-closed-or-transform, malformed fail-closed,
  live helper still fail-closes `--abi-hash`+`$out` `-optP`, recorded
  A–F identity, proposed `--info` fail-closed emits no `OptPArgvShape`.
- **Q5 DECISION:** MAY copy the proposed helper over
  `nix/optp_out_stable.py` only. MUST NOT edit wrap. MUST NOT add
  `--info`. MUST NOT complete Goal 0020. MUST NOT unblock Goal 0001.
  MUST NOT start E6/E7. MUST NOT push. MUST NOT `--rebuild`.

## After this review (governor only)

MAY copy the helper in a later coordinator turn. MUST NOT do that in
this review. First realization after MAY is coordinator-owned. No
`--rebuild` until that succeeds. MUST NOT complete Goal 0020. MUST NOT
unblock Goal 0001. MUST NOT start E6/E7. MUST NOT write
`oracle/expected/0001`. MUST NOT push. MUST NOT add `--info`.

Preserve `7kfih24k`, `wbjzpip6`, `r92vgm4a`/`rxsnqlz7`,
`0qpldayc`/`llniv2pm`/`9zx9g6p3`, `1wax7zhy`/`y7gqq93d`/`d6gjiy0`,
`gp8dpa9f`/`6276wphl`, `a1k70jpn`/`yfi9n4ly`, `jrm84gk0`/`yx4xhv14`.
