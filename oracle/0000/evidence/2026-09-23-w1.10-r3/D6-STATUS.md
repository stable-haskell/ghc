<!-- SPDX-License-Identifier: Apache-2.0 -->
# D6 size pre-check status (W1.10-r3)

**Done:** `ClassLimits.requireMethodCount` is a real pre-check on the `Codegen`
emission path (`blocks.size() + 3`) before `ClassFile.build`, with owner
attribution.

**Not done (explicit):**

1. **Constant-pool pre-check.** `requirePool` still runs *after*
   `ClassFile.build` by reading the classfile `u2` `constant_pool_count`
   (≤ 65535) and therefore cannot refuse an oversized pool; a real overflow
   throws inside `build` without a true pre-estimate. Owned follow-up: estimate
   distinct constants before `build` (Brief C / ClassEmit sharding).
2. **Method code-length estimate.** `requireMethodCode` is called only with
   compile-time constant budgets today (`64` / `192` / `256` / slot formula).
   None can reach `METHOD_CODE_MAX = 65535`. No real per-method code-length
   estimate exists yet; `CompilerAbiCheck.sizeLimitPreCheck` exercises
   `ClassLimits` directly with a large integer, not an oversized synthetic
   module.

No fake “pool > 65535 after build” or “code length hits 65535 via constant”
gate is claimed.
