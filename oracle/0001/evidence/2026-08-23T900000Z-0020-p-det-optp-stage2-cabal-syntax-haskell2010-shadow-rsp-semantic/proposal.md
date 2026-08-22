<!-- SPDX-License-Identifier: Apache-2.0 -->
# 890000Z post-materialization trace + H2010 shadow-rsp proposal (900000Z)

## Investigation verdict

**INFERENCE (offline-proved):** After `47d14740` shadow-relative rewrite succeeds and
`materialize_one` copies `cabal_macros.h` into
`shadow_root/.p-det-optp-out-stable/…`, the next failure on kv818 sibling
topology is **`unique_rsp_path(cwd)`** attempting `mkdir(cwd/.p-det-optp-out-stable)`
on read-only process cwd → **`PermissionError`**.

**FACT:** 890000Z incomplete out `kv818iqsz…` contains shadow header at
`stage2/build/host/…/build/.p-det-optp-out-stable/…/cabal_macros.h` and **no**
`ghc.*.rsp`.

**FACT:** Host package log SHA `9bf3ccec…` is byte-identical to 830000Z; line 2 is
scrubbed `OptPOutStableError` without exception message (capture off).

**FACT:** 860000Z capture ord=1: `rsp=1`, `h2010_probe=1`, writable
`shadow_root` `topo_h=8be8800b85359909`; prior failure on `5a7469c9` was
`shadow relative path escapes cwd` (fixed by 870000Z).

**Not alone proof:** absence of `ghc.*.rsp` + presence of shadow header is
**consistent with** rsp mkdir/write failure but does not uniquely identify
exception class without capture.

## Trace (47d14740, post-header)

| Step | Function | kv818 / repro outcome |
|------|----------|----------------------|
| 1 | `expand_response(user)` | 214–215 tokens; `rsp=1` |
| 2 | `library_make_shadow_root` | selects writable `build/` under `$out` |
| 3 | `rewrite_optp_argv` → `materialize_one` | header under `build/.p-det-optp-out-stable/…` |
| 4 | `approved_shadow_relative_optp` | **OK** — `-optP` with `..` toward `build/` |
| 5 | `unique_rsp_path(cwd)` | **FAIL** — `PermissionError` mkdir on read-only `cwd` |
| 6 | `escape_args` / `@` token | not reached on 47d14740 |

## Smallest remedy (Revision 20)

On `had_response_file`:

1. `writable_rsp_root(source_dirs, cwd, roots)` — first writable approved
   `source_dirs` entry (shadow_root for h2010/NIP library-make).
2. `unique_rsp_path(writable_root)` — `mkstemp` under
   `{writable_root}/.p-det-optp-out-stable/ghc.*.rsp`.
3. `atomic_write_text` — temp + `os.replace` in shadow dir.
4. `@` token via `approved_shadow_relative_optp(rsp, cwd, source_dirs, roots)`.
5. `cleanup_created` — unlink only unique `ghc.*.rsp`; retain shared headers.

## Falsifier (future wire)

Stage2 host Cabal-syntax compiles modules; no `OptPOutStableError`; rewritten
`-optP` and `@` rsp resolve under approved shadow subtree within writable roots.

## MUST NOT

Wire before `910000Z` MAY; enable capture on semantic wire; mutate live
helper/recipe; `--rebuild` incomplete outs; E6/E7; Goal completion; push.

## Tests

`tests/provenance/test_optp_stage2_cabal_syntax_haskell2010_shadow_rsp_semantic.py`
