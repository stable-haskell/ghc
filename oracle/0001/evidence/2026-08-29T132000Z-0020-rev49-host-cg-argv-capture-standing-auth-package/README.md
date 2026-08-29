<!-- SPDX-License-Identifier: Apache-2.0 -->
# Rev49 host CG argv capture standing-auth package (132000Z)

One Rule-14 supervised offline realization with:

- host bootstrap `--with-compiler` routed through existing `e4-bootstrap-ghc` (`93ef7e1`)
- `optpCgArgvCaptureBuild=true` for diagnostic harvest of host *and* build
  stage1 `Distribution.Backpack.ComponentsGraph` post-rewrite argv

Restore flake toggle after attempt. Not AC6. Not wire 20. No `--rebuild`.
No new wrapper/logger/telemetry.
