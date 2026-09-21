<!-- SPDX-License-Identifier: Apache-2.0 -->
# D6 size pre-check status (W1.10-r2)

**Done:** `ClassLimits.requireMethodCode` and `requireMethodCount` refuse with
the owning binding named when called with an oversize estimate. Method-count is
wired on the `Codegen` emission path before `ClassFile.build`.

**Not done:** constant-pool pre-check. `requirePool` after
`ClassFile.build` reads the classfile `u2` `constant_pool_count` (max 65535) and
therefore cannot refuse an oversized pool; a real overflow throws inside
`build` without owner attribution. Owned follow-up: estimate distinct constants
before `build` (Brief C), or keep with `ClassEmit` / W0.8b sharding.

No fake “pool > 65535 after build” gate is claimed.
