<!-- SPDX-License-Identifier: Apache-2.0 -->
# Wire 19: Nix same-derivation check rebuild semantics (112500Z)

Host Nix: **2.35.2**. Baseline: wire 18 out
`/nix/store/1jsdhs6s2wzq7ip8j4qc8ka66ahh39vy-ghc-jvm-native-oracle-9.14`
(drv `4wma2186…`). Out must remain; no GC.

## Prefer form (not available)

```text
nix build .#native-ghc --check
```

**FACT:** Nix 2.35.2 returns `error: unrecognised flag '--check'` for
`nix build`. That prefer form is **not** supported on this host.

## Supported non-destructive check rebuild

### Classic (used for wire 19)

```text
nix-build /nix/store/4wma2186y8iigv06dwscv0a2xld4587n-ghc-jvm-native-oracle-9.14.drv \
  --check --max-jobs 1 --cores 4 --option substitute false \
  -o .cache/native-ghc-standing-auth-wire-19-check
```

From `nix-store --realise --help` / `nix-build` check mode:

- Outputs of the derivation **must already exist**.
- Nix **rebuilds** the derivation and checks bitwise identity with existing
  outputs.
- On mismatch with `-K`, the new path is left as `/nix/store/name.check`.
- The original store path is **not** deleted by `--check`.

Offline probe (`jvm-ghc-w19-check-probe`): first build created the out; second
`nix-build DRV --check` printed `checking outputs of '…drv'…` and exited 0
while the original out remained. That is a real check rebuild, not a
store-path reuse no-op.

Wire 19 argv also sets `--option substitute false` (offline substitutes) to
match Goal 0020 network-disabled discipline (`nix build --offline` is not a
`nix-build` flag).

### Modern flake form (documented, not used)

```text
nix build .#native-ghc --rebuild
```

Help text: “Rebuild an already built package and compare the result to the
existing store paths.” Semantically the check-rebuild family. **Not** used for
wire 19 because the standing-auth argv requires `--check` and forbids the
`--rebuild` flag name (to avoid conflating with Goal folklore “no --rebuild”
of failed incomplete outs).

## Insufficient outcome (stop rule)

If a run only returns the existing output **without** performing a check
rebuild (no `checking outputs of …` / no actual rebuild work), record
**insufficient** and do **not** claim reproducibility.

## Baseline (pre-launch)

| Field | Value |
|-------|--------|
| Drv | `/nix/store/4wma2186y8iigv06dwscv0a2xld4587n-ghc-jvm-native-oracle-9.14.drv` |
| Flake `.#native-ghc.drvPath` | same drv (confirmed) |
| Out | `/nix/store/1jsdhs6s2wzq7ip8j4qc8ka66ahh39vy-ghc-jvm-native-oracle-9.14` |
| `nix-store -q --hash` | `sha256:1ppavbj533acx7bawvfyk6nsxqa5jxxxmgi3f60a65prxpdzhz5k` |
| `bin/ghc` SHA-256 | `d48ea7725e436d3e66f6854d10206024fc43154f0c406e8cb9bfef31fa2c8a7f` |
| Parent commit | `bedccea` |
