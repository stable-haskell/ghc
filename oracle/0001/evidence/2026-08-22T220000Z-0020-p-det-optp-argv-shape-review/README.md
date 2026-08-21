**VERDICT: MAY live-wire only this diagnostic (copy proposed helper over nix/optp_out_stable.py).**

<!-- SPDX-License-Identifier: Apache-2.0 -->

Fresh read-only adversarial + security review at HEAD
`5f6b437ab9ea6f7108bb0273f65c8f736136c7a9`
(subject: Propose P-DET-OPTP-ARGV-SHAPE fail-closed redacted argv diagnostic.).
Isolation: Goal 0020 active, Goal 0001 blocked, AC6 checkbox empty,
`oracle/expected/0001/` absent. No nix-build, no native-ghc, no
live-recipe edit, no E6/E7, no children, no `--rebuild`, no first
realization, no post-process, no push, no git commit. Writer
`conclusion.json` booleans were not trusted.

- `e6_may_proceed=false`
- `e7_may_proceed=false`
- `goal_0020_may_complete=false`
- `goal_0001_may_unblock=false`
- `allowlist_may_change=false`

A MAY here authorizes **only** copying
`oracle/0001/evidence/2026-08-22T210000Z-0020-p-det-optp-argv-shape/proposed_optp_out_stable.py`
over `nix/optp_out_stable.py`. It does **not** change wrap-script
shape, broaden `QUERY_PASSTHROUGH_TOKENS`, add `-I.`, restore fwrite,
start E6/E7, complete Goal 0020, unblock Goal 0001, write
`oracle/expected/0001`, `--rebuild`, or push. First realization of the
**new** drv is coordinator-owned after MAY. Stop when Cabal-7125 is
captured with the redacted shape line. No `--rebuild`.

No leak of raw argv, paths, package IDs, macros file paths, rsp
contents, env, or secret-like substrings was found in the shape line.

## Q1–Q5

- **Q1 FACT:** Live helper is frozen at SHA-256
  `7d180cb77232b860daf8d19fdf8bf0dcf620d90e1a69a716d3e3c673eb7f4260`
  (36704 bytes). Same catalog hash as the query-skip proposed helper.
  Wrap catalog SHA-256
  `28800b1e835849bf50017bc0ab7bdd98bb97a0b773e8121c550373d02ec2fe39`
  (14852 bytes). `nix/native-ghc.nix` catalog SHA-256
  `33b3e1f482e2e9bb12953707b972c7140ebcceb1b1848b2c8f30ee347ede56ae`
  (5854 bytes). Live helper has no `ARGV_SHAPE_ON_ERROR`. Proposed
  helper is
  `a754952491dce1bc9c948e74fc88bba952a3c955f2cecd845f8f43f8d296e903`
  (46354 bytes).
- **Q2 FACT:** Diagnostic emits only on `OptPOutStableError` after
  helper argv parse. Transform still raises. No shadows on the `--info`
  fail-closed path. Query-skip allowlist is still exactly
  `{--numeric-version, --print-libdir}` in live and proposed.
- **Q3 SECURITY:** Shape line uses typed placeholders. Option names and
  order are kept. Values, paths, package IDs, macros paths, and rsp
  contents are not copied. Caps 768 bytes / 40 tokens. `modes=` is
  computed over the full walk. Fail closed `err=shape-failed` if
  shaping fails. Helper never reads or logs `os.environ`.
- **Q4 FACT:** `ArgvShapeDiagnosticTests` and `LiveRecipeWiredTests`
  cover attached/separate `-optP`, `@rsp`, secret-like values, path/id
  redaction, length cap, deterministic output, main fail-closed with no
  shadows, query-skip silent, and `ARGV_SHAPE_ON_ERROR` disable.
- **Q5 DECISION:** MAY copy the proposed helper over
  `nix/optp_out_stable.py` only. MUST NOT change the skip allowlist.
  MUST NOT complete Goal 0020. MUST NOT unblock Goal 0001. MUST NOT
  start E6/E7. MUST NOT push. MUST NOT `--rebuild`.

## After this review (governor only)

MAY copy the helper in a later coordinator turn. MUST NOT do that in
this review. First realization after MAY is coordinator-owned. Stop at
the captured Cabal-7125 shape. No `--rebuild`. MUST NOT complete Goal
0020. MUST NOT unblock Goal 0001. MUST NOT start E6/E7. MUST NOT write
`oracle/expected/0001`. MUST NOT push. MUST NOT change
`QUERY_PASSTHROUGH_TOKENS`. Set `ARGV_SHAPE_ON_ERROR = False` in a
later separate commit before any AC6 run.

Preserve `7kfih24k`, `wbjzpip6`, `r92vgm4a`/`rxsnqlz7`,
`0qpldayc`/`llniv2pm`/`9zx9g6p3`, `1wax7zhy`/`y7gqq93d`/`d6gjiy0`,
`gp8dpa9f`/`6276wphl`, `a1k70jpn`/`yfi9n4ly`.
