<!-- SPDX-License-Identifier: Apache-2.0 -->
# H2010 cross-store shadow-rel semantic (060700Z)

Bounded fix for 044400Z `rel_has_store_hash` when cwd is cabal-src store and
dest is under `$out`. Offline fail-first against `base_optp_out_stable.py`
(`594d9b63…`); live helper updated; **no** capture wire; **no** heavy build.

See `root-cause.md`.
