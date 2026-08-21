**VERDICT: MAY live-wire only this classification (copy proposed helper over nix/optp_out_stable.py).**

<!-- SPDX-License-Identifier: Apache-2.0 -->

Fresh read-only adversarial review at HEAD
`e80c1d53b74fe3a9d7927737f934d7578aab3326`
(subject: Propose P-DET-OPTP-QUERY-SKIP after gp8dpa9f.).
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
`oracle/0001/evidence/2026-08-22T180000Z-0020-p-det-optp-query-skip/proposed_optp_out_stable.py`
over `nix/optp_out_stable.py`. It does **not** change wrap-script
shape, add `-I.`, restore fwrite, start E6/E7, complete Goal 0020,
unblock Goal 0001, write `oracle/expected/0001`, `--rebuild`, or
push. First realization of the **new** drv is coordinator-owned after
MAY, not this review.

## Q1–Q5

- **Q1 FACT:** Live helper is frozen at SHA-256
  `eb0209ee9ddbcc2eed7d28fdb63bfd88f7fd285702d487fac3e62d4b1baae224`
  (31689 bytes). Same catalog hash and byte length as the 29390e1
  proposed helper. New proposed helper is
  `7d180cb77232b860daf8d19fdf8bf0dcf620d90e1a69a716d3e3c673eb7f4260`
  (36704 bytes). Live/29390e1 have no `QUERY_PASSTHROUGH`; the new
  helper does.
- **Q2 FACT:** Allowlist is only `--numeric-version` (PreStartup
  `ShowNumVersion`, `putStrLn cProjectVersion`, no `runGhc`) and
  `--print-libdir` (PreLoad `PrintWithDynFlags` LibDir, `runGhc` then
  `putStrLn (f dflags)`, no `main'`). `--info` is PreLoad `ShowInfo`
  and is not allowlisted. `-E`/`-M` are PostLoad
  `needsInputsMode True`.
- **Q3 FACT:** On a pure allowlisted query the proposed helper returns
  original user argv, creates no shadows, prepends
  `-fobject-determinism`, and allows original `@` only on that skip
  path. Fake-ghc test asserts argv identity and no shadow files.
- **Q4 FACT:** Mixed query+compile, `--info`/`-E`/`-M`/other
  `--print-*`, stdin, and source-like leftovers take Revision 3
  transform or fail closed. Live helper still fail-closes the
  gp8dpa9f probe.
- **Q5 DECISION:** MAY copy the proposed helper over
  `nix/optp_out_stable.py` only. MUST NOT complete Goal 0020. MUST NOT
  unblock Goal 0001. MUST NOT start E6/E7. MUST NOT push. MUST NOT
  `--rebuild`.

## After this review (governor only)

MAY copy the helper in a later coordinator turn. MUST NOT do that in
this review. MUST NOT complete Goal 0020. MUST NOT unblock Goal 0001.
MUST NOT start E6/E7. MUST NOT write `oracle/expected/0001`. MUST NOT
push. MUST NOT `--rebuild` until a later first realization of the new
drv succeeds.

Preserve `7kfih24k`, `wbjzpip6`, `r92vgm4a`/`rxsnqlz7`,
`0qpldayc`/`llniv2pm`/`9zx9g6p3`, `1wax7zhy`/`y7gqq93d`/`d6gjiy0`,
`gp8dpa9f`/`6276wphl`.
