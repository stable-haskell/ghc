<!-- SPDX-License-Identifier: Apache-2.0 -->
# Retention fixture spec (machine-checkable, git+text only)

A future fixture runner (Muse-owned shared wiring, NOT this
directory) checks a materialized target-artifact output against these
predicates using only file reads and sha256 hashing. No compilation,
no execution, no network. Each predicate is PASS/FAIL with no
tolerance; any FAIL is a refusal, never a warning.

## Fixture inputs

- `T`: target output root under check.
- `O`: native oracle root from `artifacts/native-ghc/manifest.json`
  (`nix_output_path`).
- `F`: this spec file (pinned expectations live here, not in code).

## Predicates

1. `layout`: `T/jstg`, `T/target-db`, `T/target-lib`, `T/manifests`
   exist; `T/classes` exists and is empty.
2. `manifest_keys`: `T/manifests/artefact.json` parses as JSON and
   contains exactly the baseline keys plus `profile_id`,
   `target_requires`, `overlay_hash`; `jstg_abi`/`rts_abi` are null;
   `ghc_source_profile` is `stable-ghc-9.14` (verbatim baseline
   key — `source_profile` belongs to the JSTG-doc seam, never here).
3. `profile_distinct`: `profile_id != ghc_source_profile` and
   `profile_id` matches `^[a-z0-9]+(-[a-z0-9]+)*$`.
4. `requires_closed`: `target_requires` is a non-empty sorted
   duplicate-free list drawn from the closed feature vocabulary,
   containing `managed-snapshot-v1`; any unknown feature FAILs.
5. `modules_sorted`: `T/manifests/modules.txt` is byte-sorted,
   duplicate-free, non-empty, dotted names only.
6. `count_gate`: number of `T/jstg/**/*.jstg.json` files equals the
   `modules.txt` line count equals `jstg_modules`.
7. `flags_exact`: `jstg_flags` equals the XU-3 list `["-O1",
   "-this-unit-id ghc-internal", "-DBIGNUM_NATIVE", "-Wcompat",
   "-Wnoncanonical-monad-instances", "-XHaskell2010",
   "-XNoImplicitPrelude"]` in order.
8. `docs_profile`: every `T/jstg/**/*.jstg.json` parses as JSON and
   carries the hosted `profile_id` (no document carries the native
   profile id) with the seam's `source_profile`/ABI/`requires`
   fields present as the schema requires.
9. `db_private`: `T/target-db/package.cache` exists;
   `T/target-db/*.conf` files reference only paths under `T/`;
   no referenced path is under `O/`.
10. `abi_honest`: `T/manifests/target-packages.json` parses as JSON;
    every unit entry has `abi` matching `^[0-9a-f]{16,64}$`
    (whatever width the oracle `ghc-pkg` computes — read, never
    assumed); no `abi` equals the string `null`, `0`, or empty.
    Provenance input-hash difference alone neither requires nor
    forbids an ABI difference (identical interfaces legitimately
    keep identical hashes); the check is exact record match
    against the producer-supplied hash — never an invention,
    null, or a native-unit hash copied onto a rebuilt unit
    (comparison value: the oracle `*.conf` under `O/`, read-only).
11. `hash_hex`: every `sha256` value in every fixture-read JSON is
    64 lowercase hex digits.
12. `oracle_untouched`: no file under `O/` is newer than the oracle
    manifest's recorded build (mtime check), and the oracle
    `nix_output_hash` still verifies.
13. `separation`: no path literal under `T/manifests/` names a path
    under `O/` as an output, install, or registration location
    (oracle paths appear only in clearly-marked `*-from-oracle`
    input-record fields, if at all).
14. `retention_index`: if a bootlib-style index is present, it has
    `schema`, a `profile` block with `ghc_version`, `ghc_src`,
    `frontend`, `frontend_sha256`, `jstg_abi` plus hosted
    `profile_id`/`requires`, and a non-empty `docs` list whose
    `path`+`sha256` entries resolve to files under `T/`; any
    unit/interface naming in a doc row resolves against the
    target DB registration (unnamed-or-unregistered FAILs).

## Minimal fixture skeleton (illustrative, not a runner)

```json
{
  "target_root": "<T>",
  "oracle_root": "<O>",
  "expect": {
    "ghc_source_profile": "stable-ghc-9.14",
    "profile_id": "hosted-jdk25-v1",
    "requires": ["managed-snapshot-v1"],
    "jstg_flags": ["-O1", "-this-unit-id ghc-internal", "-DBIGNUM_NATIVE",
      "-Wcompat", "-Wnoncanonical-monad-instances", "-XHaskell2010", "-XNoImplicitPrelude"]
  }
}
```

The runner binds `<T>`/`<O>`, evaluates predicates 1–14, and exits
nonzero naming each failed predicate with the offending path.
