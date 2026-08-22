<!-- SPDX-License-Identifier: Apache-2.0 -->
# P-DET-OPTP-SHADOW-LIFECYCLE — adversarial review

**VERDICT: MAY** copy
`oracle/0001/evidence/2026-08-22T290000Z-0020-p-det-optp-shadow-lifecycle/proposed_optp_out_stable.py`
(rev 7, SHA-256 `a7af8e403bbe7baf09783a0f36d175e22830695bc6d9a4c0aab42263c7855b7c`)
over `nix/optp_out_stable.py` only.

Isolation: worktree
`/Users/angerman/.cursor/worktrees/zw3rk-jvm-ghc/lifecycle-may` at
`f8dd811daf3aeb7c36384e2f6a568cf33f790d42`. Read-only except this
evidence directory. No nix-build, no live-recipe edit, no E6/E7, no
children, no push. Writer summaries not trusted. Untracked DX1 evidence
preserved.

## Proof (FACT)

Live `main()` finally `cleanup_shadow` rmtree of shared
`.p-det-optp-out-stable` can unlink a sibling in-flight unique `@ghc.*.rsp`.
Pinned GHC 2c2ebfa8 `processArgs` handles `@rsp` without `setArg`; missing
file → `addErr` → panic `processArgs: no arg yet`. Deterministic
reproducer + oracle GHC capture close the mechanism chain. That 0rmxc88s
was solely this race remains an inference (timing), but the chain is
proven capable of the recorded symptom.

## Proposed rev 7

- `cleanup_created` unlinks only `is_unique_rsp_path` (`ghc.*.rsp` under
  shadow).
- Shared immutable shadow headers remain.
- `main()` finally does **not** call `cleanup_shadow`.
- `hashed_rel` / `rewrite_optp_argv` / `-I.`/`-iquote` refuse /
  symlink+traversal+`writable_roots` / secret redaction unchanged
  (AST body-equal for transform path).

## After MAY (coordinator only)

- MAY copy helper only; MUST NOT edit wrap or `native-ghc.nix`.
- First realization of the **new** drv is permitted.
- No `--rebuild` / AC6 until that first realization succeeds.
- AC6 still empty until two matching realizations of that drv.
- E6/E7 still forbidden.
- MUST NOT complete 0020, unblock 0001, write `oracle/expected/0001`,
  waive AC6/I-063, push, or discard DX1 evidence.

`children_active: false`
