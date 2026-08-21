<!-- SPDX-License-Identifier: Apache-2.0 -->
# P-DET-OPTP-ARGV-SHAPE — diagnostic proposal (not wired)

Fail-closed stderr diagnostic for `OptPOutStableError`. Do **not**
broaden the query-skip allowlist. Do **not** edit
`nix/optp_out_stable.py` until an isolated security/adversarial
review **MAY**. Not E6/E7. No `--rebuild` until a later first
realization of the diagnostic drv captures the failure.

Live helper remains query-skip SHA-256
`7d180cb77232b860daf8d19fdf8bf0dcf620d90e1a69a716d3e3c673eb7f4260`
(`f59ed0f`).

## FACT (a1k70jpn)

Query-skip closed wrap `--numeric-version` / `--print-libdir` with
`$out` `-optP` (rc 0). Cabal-7125 on install of `libffi-clib`,
`rts-fs`, `rts-headers` still prints only `OptPOutStableError`.
Package logs do not record the ghc argv. `--info` and other
non-allowlisted queries still fail closed.

## Purpose

Emit one structured **redacted** argv-shape line on
`OptPOutStableError` so the next first realization reveals whether
the no-source install probe is `--info` or another Mode.hs token.
The transform still raises. No shadows. No allowlist change.

## Stderr (failure only)

```
OptPOutStableError
OptPArgvShape v1 modes=--info leftover=0 rsp=0 n=3 err=no-primary-source : -optP-include -optP<macros> --info
```

- `modes=` appearance-order Mode.hs / `--print-*` tokens, or `none`.
- `leftover=` count of non-flag tokens (`<src>` / `<mod>` / `<file>`).
- `rsp=1` if the original user argv had `@file`.
- `err=` closed code from a frozen message map, else `other`.
- Token list preserves **option names and order**. Values, paths,
  package IDs, macros paths, and response-file contents are typed
  placeholders only.

## Redaction rules

Never copy user-value bytes into the line.

| Input | Output |
|---|---|
| `--info`, `-c`, `-E`, `--print-global-package-db`, … | verbatim (frozen mode / print-setting names) |
| `-optP-include` | `-optP-include` (cpp option name) |
| `-optP` `/…/cabal_macros.h` | `-optP` `<macros>` |
| `-optP/abs/foo.h` | `-optP<path>` |
| `-this-unit-id` `pkg-hash` | `-this-unit-id` `<id>` |
| `@ghc.rsp` (expanded for classification) | `rsp=1`; inner tokens redacted |
| secret-like value (`password`, `token`, `ghp_`, `-----BEGIN`, …) | `<redacted>` |
| leftover `Dummy.hs` | `<src>` |

Caps: 40 tokens, 768 ASCII bytes. Truncate the token list from the
end; **`modes=` is computed over the full walk** so `--info` after
many `-optP` still appears in the header.

Never dump `os.environ`, `--real-ghc`, `--out`, cwd, or raw argv.
If shaping itself fails: `OptPArgvShape v1 err=shape-failed`.

Constant `ARGV_SHAPE_ON_ERROR = True`. Set `False` before any AC6
run (separate commit). Success / query-skip paths emit nothing.

## Mapping (after MAY)

Copy this helper over `nix/optp_out_stable.py` **only**. Wrap script
unchanged. One supervised first realization of the **new** drv.
Stop when Cabal-7125 is captured with the shape line. No `--rebuild`.
No allowlist edit. A later source-backed review of the **captured
mode** is required before any skip-allowlist change.

## Protected

- query-skip allowlist `{--numeric-version, --print-libdir}`
- `oracle/expected/0001/`
- Goal 0020 AC6
- E6/E7
- pin `2c2ebfa8a18a017f023d3681efc98e6731281abd`
- preserve `gp8dpa9f`/`6276wphl`, `a1k70jpn`/`yfi9n4ly`
