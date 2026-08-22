<!-- SPDX-License-Identifier: Apache-2.0 -->
# Env propagation FACT

| Path | Propagates `GHC_JVM_OPTP_CAPTURE` into sandbox? |
|------|--------------------------------------------------|
| Live `nix/native-ghc.nix` buildPhase | **NO** |
| Live Cabal wrapper heredoc | **NO** |
| `nix/cabal-e1-storedir-wrapper.py` | **NO** (reads `GHC_JVM_OPTP_HELPER` only) |
| Host `GHC_JVM_OPTP_CAPTURE=1 nix build --impure .#native-ghc` | **NO** (arbitrary host env not in builder) |
| Supervisor subprocess env on `nix build` | **NO** (same sandbox isolation) |

Helper wired at `efee423` reads `os.environ.get("GHC_JVM_OPTP_CAPTURE") == "1"`.
Without derivation-internal export, capture hook stays off during configure.
