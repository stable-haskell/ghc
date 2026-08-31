<!-- SPDX-License-Identifier: Apache-2.0 -->
# 038000Z — UsageFile remap locus review (199 only)

Independent cleared-context adversarial review of
`2026-09-01T037000Z-0020-rev49-c3-fs1-leading-dash-usagefile-remap-locus`
under authorization consumed from `2026-09-01T036000Z`
(`another_control_or_locus_characterization_permitted=true`).

**Verdict:** ACCEPT-WITH-ERRATA.

**Permissions (key):**
- `fix_surface_named=true` for the **199 remap seeds only**
- `tdd_design_step_permitted=true` (design/TDD acceptance only; not impl)
- `implementation_permitted=false`, `fix_permitted=false`
- retry / Rule-14 / build / AC6 / push all false
- `root_frontier_closed=false` (34 minorities + 88 stage1 non-hi uncovered)

Scoped surface (exact):
`rts-1.0.3 absolute include / forced -include ghcversion UsageFile channel for 199 only`

See `REVIEW.md`, `review.json`, and `conclusion.json`.
