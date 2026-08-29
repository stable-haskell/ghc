<!-- SPDX-License-Identifier: Apache-2.0 -->
# Rev49 host CG argv capture standing-auth package (132000Z)

One Rule-14 supervised offline realization with:

- host bootstrap `--with-compiler` routed through existing `e4-bootstrap-ghc` (`93ef7e1`)
- `optpCgArgvCaptureBuild=true` for diagnostic harvest of host *and* build
  stage1 `Distribution.Backpack.ComponentsGraph` post-rewrite argv

Restore flake toggle after attempt. Not AC6. Not wire 20. No `--rebuild`.
No new wrapper/logger/telemetry.

## Outcome

SUCCESS exit=0 out `3h1j8bps…` / drv `cqdyhxrj…`. Harvest: 2 host + 2 build
`OptPCgArgvCapture` records. Host setup-config now embeds `e4-bootstrap-ghc`.
Flake restored false. AUTHORIZED consumed. AC6 still false.
