<!-- SPDX-License-Identifier: Apache-2.0 -->
# Isolated DX2 P-DIAG-OPT-P-SIGNATURE review

Fresh read-only adversarial review at HEAD
`0b8c85c33fddb1b51752530ee1bf53095495de27`
(subject: Record DX2 opt_P_signature probe: ghcversion-file is not
hashed.). Isolation: Goal 0020 active, Goal 0001 blocked, AC6
checkbox empty, `oracle/expected/0001/` absent. No nix-build, no
native-ghc, no `d6gjiy0/bin/ghc`, no E5 `COPY/bin/ghc`, no live-recipe
edit, no children, no post-process, no push, no E6/E7 as a live
recipe. Writer `conclusion.json` booleans were not trusted.

**VERDICT: MUST NOT complete Goal 0020.** DX2 is diagnosis only.

- `e6_may_proceed=false`
- `e7_may_proceed=false`
- `goal_0020_may_complete=false`
- `goal_0001_may_unblock=false`

Q1 raw dumps prove `-ghcversion-file` path and contents do **not**
change stored `cpp-options.signature`. That is the opposite of the
gate that would allow E6. CI absolute `CURDIR` `ghcversion-file` is a
pattern record, not AC6.

## Q1–Q5

- **Q1 FACT:** ident `(6460846d8b7714fe84f79ac41fdd5be8) []` for
  `ident_1`, `ident_2`, `A_path_a`, `A_path_b`, `B_contents_base`,
  `B_contents_alt`, `C_omit`, `rsp_optP`. NEG_optP_path
  `(c0bbbbe42271aa8ede726e071fccbc41) []`. `nooptP_gv_a` /
  `nooptP_gv_b` fingerprint0. Confirmed from **raw**
  `Dummy.hi.iface.txt` dumps, not decoded JSON booleans.
- **Q2 FACT:** 2c2ebfa8 excerpts and live store source
  `/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source` agree:
  `addGhcVersionFile` only sets `ghcVersionFile`; `addOptP` updates
  `toolSettings_opt_P_fingerprint` via `fingerprintStrings`;
  `opt_P_signature` is `(wayOptP, that fingerprint)`;
  `getGhcVersionIncludeFlags` emits pipeline `["-include", path]`;
  `ifaceCppOpts = picPOpts dflags`.
- **Q3 FACT:** live recipe still `nix/native-ghc.nix` SHA-256
  `0d162fa1fb2b506fdd0804feb24b4b5ab311f4c197813fad86851a7f9246bf67`
  with `THREADS=1`, `enableParallelBuilding=false`, `Do not add E6-E7`,
  no `ghcversion-file` rewrite; wrapper SHA-256
  `13d3d587826d0442964b547ea76d5d36bba05f37e34c33bd3def61bd562a8ee8`;
  pin `stable-ghc-9.14` @ `2c2ebfa8`; Goal 0020 AC6 checkbox empty;
  Goal 0001 blocked; `oracle/expected/0001` absent.
- **Q4 FACT:** `075200Z` `fwrite_on.iface.txt` stores fingerprint0,
  so that E6-negative did not cover in-situ non-zero `opt_P`. DX2
  ident Dummy src hash `a0ab9e4268aa5e2cdb9ebff5488d04c5` matches DX1
  `Dummy_bignum`.
- **Q5 DECISION:** `e6_may_proceed=false` (Q1 does not prove
  ghcversion-file is hashed). `e7_may_proceed=false`.
  `goal_0020_may_complete=false`. `goal_0001_may_unblock=false`.

## Raw signatures (FACT)

Read from `probes/*/Dummy.hi.iface.txt` `cpp-options` / `signature:`:

| Case | stored cpp-options.signature |
|---|---|
| ident_1 / ident_2 | `(6460846d8b7714fe84f79ac41fdd5be8) []` |
| A_path_a / A_path_b | same ident |
| B_contents_base / B_contents_alt | same ident |
| C_omit / rsp_optP | same ident |
| NEG_optP_path | `(c0bbbbe42271aa8ede726e071fccbc41) []` |
| nooptP_gv_a / nooptP_gv_b | `(00000000000000000000000000000000) []` |

`075200Z` `fwrite_on.iface.txt` line 39:
`(00000000000000000000000000000000) []`.

## Pipeline (FACT)

`probes/verbose_A_XCPP_v3/clang-E.txt` contains both
`-include …/cabal_macros.h` and
`-include …/sandbox/source/rts/include/ghcversion.h`.
That pipeline `-include` of `ghcversion.h` is **not** proof it is
hashed. A/B/C dumps keep ident signature while argv changes or omits
`-ghcversion-file`.

`verbose_A_v2/compile.stderr.txt` has no `systool:hs-cpp`. Dummy
without `CPP` does not invoke the preprocessor.

## Live recipe (FACT)

Catalog SHA-256 from root `SHA256SUMS` / `MANIFEST.json` / DX2 tests
(not recomputed; no process-exec hashlib):

- `nix/native-ghc.nix`
  `0d162fa1fb2b506fdd0804feb24b4b5ab311f4c197813fad86851a7f9246bf67`
  (5636 bytes)
- `nix/cabal-e1-storedir-wrapper.py`
  `13d3d587826d0442964b547ea76d5d36bba05f37e34c33bd3def61bd562a8ee8`
  (13166 bytes)

`THREADS=1`. `enableParallelBuilding = false`. Comment
`Do not add E6-E7`. Wrapper `exec … {OBJDET} {FWRITE} "$@"`.
`nix/` has no `ghcversion-file` string. Pin
`2c2ebfa8a18a017f023d3681efc98e6731281abd`.

## Tests (source review; not executed)

`tests/provenance/test_dx2_opt_p_signature.py` covers:

- **+ ident** raw `ident_1/Dummy.hi.iface.txt` plus decoded
- **+ NEG** decoded `NEG_optP_path` vs ident
- **− A/B/C** decoded signatures plus argv sandbox-a/b and
  fixture hashes
- **− nooptP** decoded fingerprint0
- **− E6-reopen** raw `fwrite_on.iface.txt` fingerprint0 and
  `e6_may_proceed` false

A/B/C/NEG/nooptP signature asserts go through writer-decoded JSON.
This isolation confirmed those values against the raw dumps.

## After this review (governor only)

MUST NOT complete Goal 0020. MUST NOT unblock Goal 0001. MUST NOT
start E6/E7 as a live recipe. MUST NOT write `oracle/expected/0001`.
MUST NOT push. MUST NOT treat CI `CURDIR` `ghcversion-file` as AC6.

Preserve `7kfih24k`, `wbjzpip6`, `r92vgm4a`/`rxsnqlz7`,
`0qpldayc`/`llniv2pm`/`9zx9g6p3`, `1wax7zhy`/`y7gqq93d`/`d6gjiy0`.

Coordinator computed `SHA256SUMS` after copying the isolated report.
