<!-- SPDX-License-Identifier: Apache-2.0 -->
# P-DET-OPTP-STAGE2-CABAL-SYNTAX-MAKE — root-cause trace (700000Z v2)

Read-only trace from incomplete out `5qbzcn4a…`, live helper `de900dd4`, 700000Z
v2 capture, 670000Z module list, and helper source.

## FACT (700000Z v2 capture)

From `700000Z/.../captured/cabal-syntax-optp-capture-v2.txt`:

| Field | Value |
|-------|-------|
| Site | stage2 host `Cabal-syntax-3.17.0.0` **Configuring library** |
| Exception | `OptPCaptureExc v1 err=other msg=source dir is not writable` |
| v2 shape | `modes=--make leftover=140 rsp=1 n=215 err=other` |
| rsp expansion | `OptPRspCapture v1 leftover=140 n=215` (full 140 modules + flags) |
| Macros | under `…/Cabal-syntax-3.17.0.0/build/autogen/cabal_macros.h` (9718 B) |

## FACT (probe classification)

| Predicate | Cabal-syntax v2 argv |
|-----------|---------------------|
| `is_cabal_library_make_optp_probe` | **true** (`err=other`, not `missing-source`) |
| `is_cabal_make_optp_probe` | false (no `-no-hs-main`) |
| `is_cabal_library_abi_hash_install_optp_probe` | false (has `--make`) |
| `is_pure_query_passthrough` | false (140 module leftovers) |

`setup-config` strings (5qbzcn4a): `-XHaskell2010` and `-XNoImplicitPrelude` both
present (v2 sanitized line shows `-XHaskell2010` before modules; XNoImplicitPrelude
required by probe and confirmed in setup-config).

## FACT (exact failing check)

```python
# materialize_one (live de900dd4, lines 969-972)
if not os.access(dest_root, os.W_OK):
    raise OptPOutStableError("source dir is not writable")
```

Library-make branch sets `dest_root = realpath(cwd)` via cwd-only `source_dirs`.

## FACT (offline replay)

| Case | cwd W_OK | shadow root | Result |
|------|----------|-------------|--------|
| live, readonly pkg cwd, writable `build/` | false / true | cwd | `source dir is not writable` |
| proposed, same layout | false / true | `build/` | transform OK; `-optPbuild/.p-det-optp-out-stable/…` |
| live, writable cwd | true | cwd | OK (base-class regression) |

## INFERENCE

Cabal-syntax host configure invokes wrap-ghc with read-only package dist cwd
while `-outputdir`/`-odir` aim at writable `build/` under `$out`. Cwd-only
shadow (510000Z library-make wire) is insufficient for this layout; base
Completed in the same wave because its configure cwd was writable (no OptP
lines in base package log).

## UNKNOWN

- Redacted absolute cwd and `-outputdir` paths in capture (layout inferred from
  stable-ghc-9.14 stage2 tree + 670000Z forensic paths).
- Whether all future library packages share this cwd/outputdir split (fallback
  is conservative; probe unchanged).
