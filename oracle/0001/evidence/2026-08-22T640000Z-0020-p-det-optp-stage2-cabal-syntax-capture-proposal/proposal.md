<!-- SPDX-License-Identifier: Apache-2.0 -->
# P-DET-OPTP-STAGE2-CABAL-SYNTAX — capture enablement proposal (not wired)

## Problem (FACT)

630000Z install abi-hash wire (`1bc406a`, incomplete out `m9cw7y7s`):

| Package | Result |
|---------|--------|
| hp2ps / unlit / base-4.22.0.0 | **Completed** (base install fixed) |
| Cabal-syntax-3.17.0.0 (host rebuild) | **Failed** `[Cabal-7125]` exit 2 |

Nix log excerpt (FACT):

```
Starting     Cabal-syntax-3.17.0.0 (lib)
Building     Cabal-syntax-3.17.0.0 (lib)
…
Error: [Cabal-7125]
Failed to build host:Cabal-syntax-3.17.0.0 … exit code 2
```

Capture env **off** → no `OptPArgvCapture` line. No `OptPOutStableError` in
retained log either. **Failing wrapped `ghc` argv is unknown.**

## Hypothesis (falsifiable)

Re-applying bounded enablement (`420000Z` class: `proposed_native_ghc.nix` +
flake `native-ghc-capture` fragment) on live helper `de900dd4…` exports
`GHC_JVM_OPTP_CAPTURE=1` inside **one** supervised NEW-drv
`.#native-ghc-capture --offline` build, yielding `OptPArgvCapture v1` at the
**Cabal-syntax-3.17.0.0** host-rebuild failure site (if wrapper participates).

Falsifier: capture build reaches Cabal-syntax failure without any
`OptPArgvCapture` in nix-build or package log (failure not wrapper-visible).

## MAP (bounded; not wired; requires fresh 650000Z MAY)

1. Copy `proposed_native_ghc.nix` over `nix/native-ghc.nix` only.
2. Insert `proposed_flake_packages.fragment` (`.#native-ghc-capture` only).
3. Remove enablement per `flake_enablement_removal.md` (no stray `};`).
4. One supervised NEW-drv `nix build .#native-ghc-capture --offline` (not
   `--rebuild idk3w4z…` / `m9cw7y7s…`).
5. Extract `OptPArgvCapture` from Cabal-syntax failure context if present.
6. **Remove enablement** before any Cabal-syntax semantic MAY or AC6.

## MUST NOT

- Wire before 650000Z MAY
- Semantic guess or edit `nix/optp_out_stable.py` without capture + separate MAY
- Leave capture enablement for AC6 / routine `.#native-ghc`
- `--rebuild` incomplete outs (`m9cw7y7s`, `idk3w4z`, `m2rny7q1`, `pgcg3a3n`,
  `fn83yaj`, `0c76rq9`)
- E6/E7, Goal completion, oracle/expected change, push

## Flake removal regression

`flake_after_enablement_removal.nix` matches live `flake.nix` (`da4f6fc3…`).
Tests verify fragment insert/remove round-trips to golden and `nix flake metadata`
succeeds offline on removed flake.

## Tests

`tests/provenance/test_optp_stage2_cabal_syntax_capture_proposal.py` — live
fail-first; 630000Z failure facts; enablement pins; flake eval guard.
