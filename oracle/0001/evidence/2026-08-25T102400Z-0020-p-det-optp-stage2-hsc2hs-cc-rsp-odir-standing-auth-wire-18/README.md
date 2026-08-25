<!-- SPDX-License-Identifier: Apache-2.0 -->
# Standing-auth semantic wire 18 (102400Z) — Revision 41 success

Valid-supervised semantic wire 18 under helper `84af39af…` (Revision 41 /
parent `baaf0ba`). **Exit 0.** Wall ≈1880.3s.

| Field | Value |
|-------|--------|
| Out | `/nix/store/1jsdhs6s2wzq7ip8j4qc8ka66ahh39vy-ghc-jvm-native-oracle-9.14` |
| Drv | `/nix/store/4wma2186y8iigv06dwscv0a2xld4587n-ghc-jvm-native-oracle-9.14.drv` |
| Out hash | `sha256:1ppavbj533acx7bawvfyk6nsxqa5jxxxmgi3f60a65prxpdzhz5k` |
| Binary SHA-256 (`bin/ghc`) | `d48ea7725e436d3e66f6854d10206024fc43154f0c406e8cb9bfef31fa2c8a7f` |
| Supervision | Valid launch (`launch-verification.json` ok); `done exit=0` |
| Label | **semantic** |
| Rev41 Cc `@rsp` falsifier | **Met** (full oracle realized; `hsc2hs` present) |

## Classification (FACT)

This is **one successful realization** of `.#native-ghc`. It is **not**
reproducibility proof and **not** Goal 0020 completion. The committed
`artifacts/native-ghc/manifest.json` was **not** rebound to this out.

## Post-completion verifier

`launch-verification-complete.json` reports `ok: false` /
`supervisor_not_alive` because the supervisor has exited. That is the
expected post-mortem shape (same as prior wires). It does **not** invalidate
the live `launch-verification.json` (`ok: true`) or the `done exit=0` footer.

## Evidence

| Item | Path |
|------|------|
| Artifact checks | `ARTIFACT-CHECKS.md` |
| Measurements | `measurements.json` |
| Launch verification | `launch-verification.json` |
| Complete (post-exit) | `launch-verification-complete.json` |
| Logs | `wrapper.log`, `supervise.stdout`, `nix-build.stderr.log` |

## Profile

stable-ghc-9.14 / offline / `--max-jobs 1` / `--cores 4` / no `--rebuild`.
Wall 14400 / no-output 3600. `AUTHORIZED` local only.

## Next (explicit)

Second supervised offline realization of the **same** drv/output identity
must match recorded `nix_output_hash` / `binary_sha256` before AC6 or Goal
completion. **Do not start wire 19** until this success record is committed
and that reproducibility criterion remains explicit.
