<!-- SPDX-License-Identifier: Apache-2.0 -->
# P-DET-OPTP-STAGE2-CABAL-SYNTAX-HASKELL2010-SHADOW-RELATIVE semantic proposal (870000Z, not wired)

## Trigger (FACT, 860000Z)

Supervised capture drv `4238vijp…` ord=1 host Cabal-syntax:

- `h2010_probe=1`, `fail_clause=none`, `mod=140`, `n=215`, `rsp=1`
- Transform branch `h2010_library_make` order=4 (not `identify_source_dirs`)
- Shadow `library_make_shadow branch=writable topo_h=8be8800b85359909 w_ok=1`
- Exit **exactly** `OptPCaptureExc … msg=shadow relative path escapes cwd`
- **INFERENCE:** predicate match + writable shadow selection succeed; post-match
  `-optP` rewrite rejects sibling cwd/shadow topology.

## Sanitized topology (stable-ghc-9.14 layout)

All paths are under approved immutable `$out` (oracle derivation root). Store
hashes are redacted as `<store>`.

```
$out/
  stage2/build/host/<triple>/Cabal-syntax-3.17.0.0/build/     ← shadow_root (-outputdir/-odir), writable
    autogen/cabal_macros.h                                   ← absolute -optP source ($out-relative)
    .p-det-optp-out-stable/<suffix>/cabal_macros.h           ← materialized shadow dest
  stage2/src/host/<triple>/Cabal-syntax-3.17.0.0/src/Distribution/  ← process cwd (read-only)
```

| Role | Relationship |
|------|----------------|
| `$out` | Approved immutable build/output root; `writable_roots(cwd, out)` includes `realpath(cwd)` and `realpath(out)` |
| `cwd` | GHC process cwd under `stage2/src/…/src/Distribution`; read-only in capture |
| `-optP` input | Absolute path under `$out/stage2/build/…/autogen/cabal_macros.h` (not under cwd) |
| `shadow_root` | First writable `-outputdir`/`-odir` candidate under roots; sibling `stage2/build/…/build/` |
| `source_dirs` | `[shadow_root]` from `library_make_shadow_root` |
| Materialized dest | `shadow_root/.p-det-optp-out-stable/<out-suffix>/cabal_macros.h` |
| Base relative token | `relpath(cwd, dest)` requires `..` (sibling subtrees); bare `..` rejection fires |

## Smallest rule (Revision 19)

Replace bare `relpath` + `..` rejection in `rewrite_optp_argv` with
`approved_shadow_relative_optp`:

Permit `..` components **only when all** hold:

1. `dest_under_approved_shadow(dest, source_dirs)` — dest under
   `{sd}/.p-det-optp-out-stable/` for some `sd` in `source_dirs`;
2. `is_under_any(dest, roots)` — dest stays in writable roots;
3. `rel = relpath(dest, cwd)` is non-empty, relative, no NUL;
4. `rel_has_store_hash_component(rel)` is false (store-hash-independent string);
5. `realpath(join(cwd, rel)) == realpath(dest)` — no symlink/canonical drift.

Otherwise raise `shadow relative path escapes cwd` (unchanged message).

**Preserves:** GHC cwd-relative `-optP` semantics; deterministic `.hi` flags;
child-build topology without `..` unchanged; query/NIP probes unchanged.

**Rejects:** arbitrary traversal, symlink escape, cross-root/store escape,
missing roots, absolute leakage, store-hash path components, ordinary invocations
(no probe match → no new path).

## Hypothesis (falsifiable)

After semantic wire, stage2 host Cabal-syntax compiles modules; no
`OptPOutStableError`; rewritten `-optP` resolves under approved shadow subtree
of `source_dirs` within `roots`.

## MAP (not wired; requires fresh `880000Z` MAY)

1. Copy `proposed_optp_out_stable.py` (`47d14740…`) over `nix/optp_out_stable.py` only.
2. One supervised NEW-drv `.#native-ghc` (no capture env).
3. Falsifier check per hypothesis.
4. Revert helper to `de900dd4…` if falsified.

## MUST NOT

- Wire before `880000Z` MAY
- Enable capture env on semantic wire
- Mutate live helper/build recipe in this slice
- `--rebuild` incomplete outs (`q1ggqd1`, `346c8c7`, `12kacb1j`, etc.)
- E6/E7, Goal completion, oracle/expected change, push

## Tests

`tests/provenance/test_optp_stage2_cabal_syntax_haskell2010_shadow_relative_semantic.py`
