<!-- SPDX-License-Identifier: Apache-2.0 -->
# P-DET-OPTP-OUT-STABLE — complete proposal (not wired)

Not a live-recipe change. Do **not** edit `nix/native-ghc.nix` or
`nix/cabal-e1-storedir-wrapper.py` until an isolated review **MAY**.
Do **not** start a native-ghc build. Not E6/E7.

DX3: Dummy `cpp-options.signature` is
`fingerprintStrings [ $out/stage2/…/autogen/cabal_macros.h, "-include" ]`
with first `$out` = `y7gqq93d` and `--rebuild` `$out` = `d6gjiy0`.
Replacing that string with a path that does not exist would change
the hash and **break CPP** (`-include` would fail). This proposal
keeps the bytes and changes only the hashed string.

## Mapping (after MAY)

Host wrap **only** (E4 farm `wrapper_script`). Never CLI
`--ghc-options`. Never live `strip` of `-optP`.

1. Remove DX1 `-fwrite-if-self-recomp-flags` from the wrap (diagnostic
   separated; this remediation drv must not mix fwrite).
2. Keep `-fobject-determinism`.
3. Replace the bash `exec real_ghc … "$@"` with a Python helper
   (`proposed_optp_out_stable.py` `main`: `--real-ghc` `--out` `--`
   user argv; absolute interpreter) that:
   - expands `@rsp` with pinned GHC 2c2ebfa8 semantics and fails closed;
   - for each `-optP` value that is an **absolute regular file under
     the current `$out`**, copies it to a deterministic relative
     shadow under the writable build cwd and substitutes that relative
     path;
   - leaves every other `-optP` value **byte-for-byte** unchanged
     (`-optP-include`, `-optP-D…`, `-optP-Wno-…`, non-`$out` files);
   - execs real stage1 GHC with `-fobject-determinism` and the
     rewritten argv (re-emitted `@rsp` when the original used `@`).

Build GHC 9.8.4 is never wrapped (`is_stage1_ghc14_given` false).

## GHC `@rsp` (2c2ebfa8)

- Cabal 3.17 writes one argument per line with
  `escapeResponseFileArg` (backslash-escape space, `'`, `"`, `\`).
- GHC `unescapeArgs` / `escapeArgs` (`GHC.Internal.ResponseFile`).
- GHC **driver** `processArgs` expands `@file` **recursively** after
  unescape. `expandResponse` itself is one-level; wrap must recurse
  like the driver.
- Fail closed: missing file, symlink rsp, non-regular rsp, too large,
  too deep (32), empty `@`, NUL, decode error. Do **not** pass the
  original `@file` through (that would keep `$out` in the hash).

## Shadow path

Cwd = wrap cwd = Cabal/GHC cwd. Do not `chdir`.

For `-optP/ABS` where `ABS` is a regular file under `$out`:

- suffix = posix path relative to `$out` (`stage2/build/host/…/cabal_macros.h`);
- reject `..`, empty, extra `/`, `$out` itself;
- `lstat`: not a symlink, `S_ISREG`;
- `realpath(ABS)` still under `realpath($out)`;
- dest = `{cwd}/.p-det-optp-out-stable/{suffix}`;
- atomic copy (`mkstemp` in dest dir, `os.replace`);
- require dest bytes == source bytes;
- replace `-optP` value with the **relative** dest
  (`.p-det-optp-out-stable/stage2/…/cabal_macros.h`).

Relative hashed strings contain neither `$out` nor the sandbox nonce.
CPP `-include` opens the copy (same bytes).

Apply to **every** `$out` `-optP` file, not only Dummy
`cabal_macros.h` (ghc-prim, base, Cabal, compiler Id extras that are
files under `$out`). `-optP-D` / `-optP-Wno-nonportable-include-path`
are not files: unchanged.

## Concurrency, cleanup, logging

- E5 `THREADS=1`; copies still use unique tmp + `replace`.
- After GHC exits (success or fail), delete only
  `{cwd}/.p-det-optp-out-stable/` (never `$out` files).
- No env dumps, no rsp bodies, no secrets on stderr. Fail messages
  name the error class only.

## 9.8.4

Wrap-only. `--with-build-compiler` stays bootstrap 9.8.4.
A leak of this helper to 9.8.4 is a fail-closed defect (9.8.4 would
still run; the helper is the wrap `ghc` only).

## Two-realization AC6

New drv (wrap NAR + helper). Supervise two realizations of **that**
drv (`nix build` then `nix build --rebuild`), wall 14400 s, no-output
1200 s, `--max-jobs 1 --cores 4 --offline`. Success: Nix output hash
or `bin/ghc` SHA-256 match. Preserve `0qpldayc`, `1wax7zhy`,
`y7gqq93d`, `d6gjiy0`. Matching this drv is **not** Goal 0020
completion.

## Rollback

Revert the wrap to E5+DX1 (`exec real_ghc -fobject-determinism
-fwrite-if-self-recomp-flags`) if 9.8.4 sees the helper, if Dummy CPP
fails, or if AC6 of the new drv fails. Do not weaken AC6.

## Protected

- `oracle/expected/`, Goal 0001 criteria, `state/goal-state.json`
- E6 `-ghcversion-file`, E7 `-no_uuid`
- `stable-ghc-9.14` @ `2c2ebfa8a18a017f023d3681efc98e6731281abd`
- Live wrap SHA-256 `13d3d587…` until MAY wiring
- INV-TEST-001/002/003

## Tests (this slice)

`tests.provenance.test_optp_out_stable`: unescape/escape, nested
`@rsp`, fail-closed missing/symlink/depth, Dummy-like rsp, Id extra
`-optP-D`/`-Wno`, non-`$out` unchanged, traversal/symlink escape,
byte-identical copy, order, concurrent copy, proposed wrap has no
fwrite. Live wrap still has fwrite and does **not** rewrite `-optP`.

## Gate

Isolated review must say **MAY** before any live wrap edit. MUST NOT
complete Goal 0020, unblock 0001, write `oracle/expected/0001`, or
push even after MAY.
