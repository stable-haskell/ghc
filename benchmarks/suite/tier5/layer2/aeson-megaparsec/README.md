# `aeson-megaparsec` — BLOCKED pending pin approval (`blocked-pending-pin-approval`)

## Status

This Tier 5 Layer 2 family is **not implemented**. `aeson` and `megaparsec`
source tarballs are not pinned in [`nix/hackage-tarballs.nix`](../../../../../nix/hackage-tarballs.nix),
and `AGENTS.md` forbids adding unverified downloads, mutable dependencies,
or unapproved pins. No `aeson`/`megaparsec` code is vendored here, and no
substitute implementation is offered: a hand-rolled JSON parser in place of
`aeson` would misrepresent the macro-benchmark's purpose (idiomatic
production `ByteString -> Value` / typed `FromJSON` + `ToEncoding` `Builder`
throughput plus `megaparsec` streaming parser performance).

`scripts/run_tier5_suite.py` reports this family as
`skipped-pending-pin-approval` in every mode and never fabricates a pass.

## What unblocks it

An explicit user decision approving the exact minimal tarball closure below
(versions to be confirmed against the pinned Stackage/GHC 9.14 set at
approval time; hashes recorded in `nix/hackage-tarballs.nix` before any
implementation begins):

- `aeson` (JSON `Value`, `FromJSON`/`ToJSON`, `ToEncoding` `Builder`)
- `megaparsec` (streaming parser combinators)
- Transitive closure typically required by the above: `attoparsec` (already
  covered transitively? verify at approval), `base-compat`, `dlist`,
  `hashable`, `integer-conversion`, `network-uri`, `primitive`,
  `scientific`, `strict`, `text-iso8601`, `text-short`, `these`,
  `time-compat`, `unordered-containers`, `uuid-types`, `vector`,
  `case-insensitive` (megaparsec), `parser-combinators` (megaparsec).

## Planned workload (post-approval)

Direct `ByteString -> Value` decoding, typed `FromJSON` decoding with
`String`-free error paths, `ToEncoding` `Builder` re-encoding, and a
`megaparsec` streaming parser over the same corpus, complementing the
`[Char]`-based `tier4/json-parse-render` family with idiomatic production
JSON/parsing. Calibrated parameters will mirror the suite convention
(`parameters` for full scale, `smoke_parameters` for `< 5 s` functional
checks) once the closure above is pinned.
