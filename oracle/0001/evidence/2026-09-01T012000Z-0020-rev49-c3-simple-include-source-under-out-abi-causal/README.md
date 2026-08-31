<!-- SPDX-License-Identifier: Apache-2.0 -->
# 012000Z — source_under_out → ABI causal control (offline)

Authorized by `011000Z` review. No production edit, no Nix/oracle build, no Rule-14, no AC6, no push.

## Fixture

- `fixtures/PathSens.hs` — reduced from `Data.Format` `parseReader`/`formatShow` (CallStack/SrcLoc class).
- `fixtures/CppSens.hs` + `payload.h` — CPP/UsageFile include arm.

Equal-length absolute roots under ephemeral `/tmp/012000Z-srcout-abi-*`.

## Results (GHC 9.14, `-O`)

| Arm | Result |
| --- | --- |
| Positive: distinct abs roots | ABI+iface differ; `.o` equal after token canon |
| Treatment: relative `PathSens.hs` | ABI+iface+.hi+.o equal |
| Treatment: shared stable abs prefix | equal |
| Negative: different equal-length prefix | fingerprints change |
| `-O0` abs roots | ABI+iface equal (byte-identical `.hi`) — `-O` required |
| CPP abs `-I` | iface differs; ABI equal |
| CPP rel `-I` | equal (UsageFile canonicalized) |
| Rel module + abs `-I` | still differs → **two loci** |

GHC 9.8.4: positive abs divergence not reproduced for this fixture; relative treatment still equal.

## Production locus (pinned, not edited)

See `production-locus-pin.json`:

1. **source_under_out / ABI** — `nix/optp_out_stable.py` `absolutize_non_optp_path_args` / `resolve_relative_source_filename` → `ghc_argv_after_transform` (source-file argv; currently absolutizes).
2. **UsageFile `-I`** — `stabilize_out_rooted_includes_and_outdirs` (already relative SHADOW for `$out` `-I`).

Same single mechanism does **not** cover both.

## Gates

First `make check` after `7dd76a7` failed on isolated D9c flake `test_identity_verification_failure_enriches_exact_proc` — log preserved under `serial-gates/make-check-FIRST-FAIL-*`. Clean check log also preserved. Failure not hidden.

## Permissions

All of `fix_surface_named`, TDD, implementation, Rule-14, build, AC6, push remain **false** pending `013000Z` adversarial review.
