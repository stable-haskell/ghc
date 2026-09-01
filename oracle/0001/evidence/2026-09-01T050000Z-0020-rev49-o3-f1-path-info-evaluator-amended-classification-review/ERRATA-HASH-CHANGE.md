<!-- SPDX-License-Identifier: Apache-2.0 -->
# Errata — characterization after 050 changes test-file hash

050 `ACCEPT-WITH-ERRATA` classified two P1 gaps. Characterization
edits follow this review and **change** the SHA-256 of
`tests/provenance/test_nix_path_info_store_local_049000Z.py`
(pre-characterization
`f3efd12062f5f2a1491a2410f5522e64db5c40d535e677c0ddae130cf8241cad`;
post-characterization
`26f5bb146d93fb5ebf8799df497e630338085fcd27f1bf9c542306c7976be8a9`).

Raw 047 bytes are **not** edited. Frozen 049 `green-unittest.log`
(19-test, SHA-256
`3facdb15fd10b315edea4eaede1c9cb11d2b6440d132c5b7d53b960909cc7699`)
is **not** overwritten.

**Post-fix read-only closure is required before integration**,
before a distinct amended-classification record, before
`docs/progress` update, and before serial gates.

Also required of that closure: verify 050 timestamp **source labels**
and chronology (`ERRATUM-RECORDED-AT-UTC.md`).
`2026-09-01T05:16:15Z` is sibling Codex supervisor host `date -u`,
not coordinator receipt. `2026-09-01T05:17:41Z` is
`coordinator_observed_now` (Sol/Grok `date -u`). Do not backdate
`recorded_at_utc`.

No build, same-drv `--check`, AC6, reset/rewrite, or push.
