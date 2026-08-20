<!-- SPDX-License-Identifier: Apache-2.0 -->
# Coordinator decision: happy-lib-2.1.7 hash adjudication

Goal 0020 stays **active**. Goal 0001 stays **blocked**.
`oracle/expected/0001/` is absent. Native GHC was **not** started.
No pin was changed in this commit.

| Item | Value |
|---|---|
| Valid review | `0020-happy-lib-hash-adjudication` |
| Subagent | `01a01ffe-54ee-7b13-b2df-3bed3bf53675` |
| Base commit | `00b0eb3071c931cdcf2a2044cce432388a17632b` |
| Isolation | committed worktree at that SHA |
| Coordinator `git rev-parse` | `00b0eb3071c931cdcf2a2044cce432388a17632b` |
| Verdict | **transcription-only** |

## Coordinator decision

Accept the review.

- Independent multi-tool hashes of the realized FOD, the offline tarball
  dir copy, the host-bootstrap cache tarball, and a live Hackage GET all
  equal `f625b2c4a3f2b5fafa3c560fa8757502cc8de83d9a84c2692fc943380900f269`
  (94227 bytes).
- Hackage-security `01-index` `happy-lib/2.1.7/package.json` records the
  same SHA-256, MD5 `fcdcd9536039c8718aef98de18dfd71e`, and length 94227.
- Embedded `happy-lib.cabal` SHA-256 matches evidence
  `e15498775b118d8985275573e2659d248e66f75e076f09adb85be38e4edfb0dd`.
- FOD `outputHash` / matrix `nix_base32`
  `0sgj004khhy95xlw514s7pl8vk02fmssh3sn7kxgmdgjlg2b49gn` and SRI
  `sha256-9iWyxKPytfr6PFYPqHV1AsyN6D2ahMJpL8lDOAkA8mk=` convert to the
  realized **c**-digit hex, not the documented **b**-digit hex.
- The incorrect digit was introduced in `matrix.json` at `ae6a0d4` and
  duplicated into `sources/manifest.json` and tests at `0d696d9`. The
  host-cache file hashes to **c**, so this is a recording error, not a
  second tarball.

**F20-IDX-HASH-TYPO** (medium, accepted): correct the duplicated raw
SHA-256 in a **later** commit. Do **not** change
`nix/hackage-tarballs.nix` (nix32 already correct). Do **not** rewrite
`2026-08-20T161208Z-0020-stage1-index-units-fod-hash-mismatch`.

Do **not** start native GHC in this commit.
