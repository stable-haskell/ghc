<!-- SPDX-License-Identifier: Apache-2.0 -->
# T1 first realization harvest

Out `g9glfjsy…` / drv `37vifr7r…` exit 0 (~2256s reattach-supervised).

## Checks
- Stage1 tool Paths_*.hs embed only declared out hash (not eeee)
- Paths_Cabal* remain eeee-only (Option A not broadened)
- Paths_alex datadir exists with AlexTemplate.hs; alex smoke compiles a tiny lexer
- show-iface (GHC 9.8.4): Paths_alex/happy/hsc2hs src_hash == md5(hs)
- L1 NoRegs MachRegs UsageFile still shadow-clean

AC6 false. Same-drv --check next.
