<!-- SPDX-License-Identifier: Apache-2.0 -->
# P-DET-OPTP-OUT-STABLE — complete proposal (not wired)

Revision 3. Addresses isolated review 6702f19 (HEAD of that review:
`c35c213`). Do **not** edit `nix/native-ghc.nix` or
`nix/cabal-e1-storedir-wrapper.py` until an isolated review **MAY**.
Do **not** start a native-ghc build. Not E6/E7. Do **not** add a broad
`-I.` / `-iquote .` search path.

DX3: Dummy `cpp-options.signature` is
`fingerprintStrings [ $out/stage2/…/autogen/cabal_macros.h, "-include" ]`
with first `$out` = `y7gqq93d` and `--rebuild` `$out` = `d6gjiy0`.
Replacing that string with a path that does not exist would change
the hash and **break CPP**. This proposal keeps the bytes and changes
only the hashed string.

## Mapping (after MAY)

Host wrap **only** (E4 farm `wrapper_script`). Never CLI
`--ghc-options`. Never live `strip` of `-optP`.

1. Remove DX1 `-fwrite-if-self-recomp-flags` from the wrap (diagnostic
   separated; this remediation drv must not mix fwrite).
2. Keep `-fobject-determinism`.
3. Replace the bash `exec real_ghc … "$@"` with a Python helper
   (`proposed_optp_out_stable.py` `main`: `--real-ghc` `--out` `--`
   user argv; absolute interpreter; absolute `$out`) that:
   - expands `@rsp` with pinned GHC 2c2ebfa8 semantics and fails closed;
   - identifies **primary sources** from the expanded argv using pinned
     GHC/Cabal leftover semantics (`parseModeFlags`, DynFlags
     HasArg/SepArg/Prefix, `partition_args`, `-x`, `guessTargetId`,
     Finder `source_exts` on `-i` paths);
   - for each `-optP` value that is an **absolute regular file under
     the current `$out`**, copies it under **every** primary source
     directory for that invocation **and under cwd** (Darwin clang
     `-include REL` is cwd-relative; nested quote-include uses
     dirname(source));
   - substitutes the **same** stable relative string
     `.p-det-optp-out-stable/$out-suffix` (no `$out`, no sandbox nonce);
   - does **not** add `-I.` or `-iquote .`;
   - leaves every other `-optP` value **byte-for-byte** unchanged;
   - execs real stage1 GHC with `-fobject-determinism` and the
     rewritten argv (re-emitted unique `@rsp` when the original used `@`);
   - cleans every created shadow path after GHC exits.

Build GHC 9.8.4 is never wrapped (`is_stage1_ghc14_given` false).

## Why not `-I.` (6702f19)

Do **not** add `-I.` / `-iquote .`. Cabal Dummy argv has
`-I $build{/autogen,/global-autogen,}` and **no** `-I.`. Adding `-I.`
would make cwd quote includes succeed for names that previously failed.
A cheap Darwin clang probe shows `#include "unrelated.h"` from
`compiler/GHC/` does **not** see `cwd/unrelated.h` and **does** see it
with `-I.`. That is not semantically harmless.

## Include lookup (cheap Darwin clang probe, FACT)

- `clang -include REL` opens `REL` relative to **process cwd**, not
  `dirname(source)`. Nested-only shadow: `-include` fails. Cwd shadow:
  nested `compiler/GHC/Id.hs` `-include` succeeds.
- `#include "REL"` from a nested primary source opens `REL` relative to
  `dirname(source)`. Cwd-only: that quote-include misses. Nested-dir
  shadow: it hits.
- 6702f19's GCC-docs inference ( `-include` ≡ quote-include of the
  primary source) is **not** Darwin clang `-include` behavior. Source-dir
  copies remain required for nested quote-include and for documented GCC
  `-include`. Cwd copies are required because live Darwin `-include`
  lookup uses cwd.

The wrap therefore copies the same relative shadow under **every
primary source directory and cwd**, and does not add `-I.`.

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

## Source identification (pinned GHC/Cabal argv)

After `@` expansion, walk flags using the frozen 2c2ebfa8
HasArg/SepArg/Prefix/OptPrefix/Mode tables (longest match, `dropEq`).
Leftovers go through `partition_args` (`-x` / `-x none` / object
suffix → objs). Each source token:

- `-` (stdin): cwd-lookup mode; materialize under cwd only.
- path with a source suffix (`.hs`, `.lhs`, `.hs-boot`, `.c`, …):
  that file must exist as a regular non-symlink; dirname is the dest
  root. Absolute and relative paths are joined to wrap cwd.
- no suffix: `guessTargetId` — unique `token.hs` xor `token.lhs` under
  cwd, else `looksLikeModuleName` and Finder over `-i` dirs with
  `hs/lhs/hsig/lhsig`. Default importPaths is `["."]` until bare `-i`
  clears (Cabal Dummy: `-i` then `-i.` plus autogen dirs).
- generated sources: file path (including `$out/.../autogen/Paths_*.hs`)
  or module name resolved via `-i` autogen.
- multiple inputs: unique dirname of each resolved file.
- fail closed: missing file, 0 Finder hits, >1 Finder hits, `.hs` and
  `.lhs` both present for the same token, leftover that is not a
  module/file/stdin, source dir outside the writable tree.

Cabal 3.17 `ghcOptInputModules` lists every library module (`Dummy`,
`GHC.Id`, …) on `--make`. `ghcInvocation` sets process cwd to the
package srcdir and does not pass `-working-dir`.

## Shadow path

Do not `chdir`. Do not add `-I.` / `-iquote .`.

For `-optP/ABS` where `ABS` is a regular file under `$out`:

- suffix = posix path relative to `$out`;
- reject `..`, empty, extra `/`, `$out` itself, `SHADOW` in suffix;
- `lstat`: not a symlink, `S_ISREG`;
- `realpath(ABS)` still under `realpath($out)`;
- hashed string (same for every source dir) =
  `.p-det-optp-out-stable/{suffix}`;
- dest = `{sourceDir}/.p-det-optp-out-stable/{suffix}` for each
  primary source dir, and `{cwd}/.p-det-optp-out-stable/{suffix}`
  because Darwin clang `-include` lookup uses cwd;
- dest must stay under writable roots: `realpath(cwd)` and
  `realpath($out)` (Nix build tree / package srcdir / autogen);
- source dir must be a writable directory (`os.access W_OK`);
- reject symlink/traversal escapes of dest or source dir;
- atomic copy (`mkstemp` in dest dir, `os.replace`); idempotent if
  dest already has identical bytes; fail if dest exists with
  different bytes;
- require dest bytes == source bytes.

Apply to **every** `$out` `-optP` file, not only Dummy
`cabal_macros.h`. `-optP-D` / `-optP-Wno-nonportable-include-path`
are not files: unchanged.

Never write outside the writable source/build tree.

## Concurrency, cleanup, logging

- E5 `THREADS=1`; copies still use unique tmp + `replace`.
- After GHC exits, unlink every created shadow file (and empty
  `.p-det-optp-out-stable` parents) under the writable roots. Also
  delete `{cwd}/.p-det-optp-out-stable/` used for unique rsp names.
  Never delete `$out` inputs or source files.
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
-fwrite-if-self-recomp-flags`) if 9.8.4 sees the helper, if Dummy or
nested-module CPP fails, or if AC6 of the new drv fails. Do not
weaken AC6.

## Protected

- `oracle/expected/`, Goal 0001 criteria, `state/goal-state.json`
- E6 `-ghcversion-file`, E7 `-no_uuid`
- `stable-ghc-9.14` @ `2c2ebfa8a18a017f023d3681efc98e6731281abd`
- Live wrap SHA-256 `13d3d587…` until MAY wiring
- INV-TEST-001/002/003

## Tests (this slice)

`tests.provenance.test_optp_out_stable`: previous argv/`@rsp` tests,
plus nested `compiler/GHC/Id.hs`, two sources in different
directories, module name `Dummy` via `-i.`, `-x hs` generated
absolute autogen source, missing source, stdin, read-only source dir,
malicious suffix / symlink source dir, concurrent identical nested
creation, ambiguous two `-i` hits, and a cheap Darwin clang `-E`
probe: nested preprocessing succeeds with the exact original macros
bytes and `local.h`; `#include "unrelated.h"` from the nested dir
does not see `cwd/unrelated.h` unless `-I.` is added (so the wrap
must not add it); cwd-only shadow still fails for nested `-include`
(6702f19 hole). Live wrap still has fwrite and does **not** rewrite
`-optP`.

## Gate

Isolated review must say **MAY** before any live wrap edit. MUST NOT
complete Goal 0020, unblock 0001, write `oracle/expected/0001`, or
push even after MAY. Only a MAY can authorize live wiring. This
revision is still proposal-only.
