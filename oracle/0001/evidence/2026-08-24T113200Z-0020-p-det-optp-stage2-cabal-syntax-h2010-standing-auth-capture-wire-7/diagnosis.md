<!-- SPDX-License-Identifier: Apache-2.0 -->
# 113200Z standing-auth wire 7 — diagnosis

Valid foreground supervision. Helper `2208328d…` (103000Z separate split).

| Field | Value |
|-------|--------|
| Parent | `b793365` |
| Drv | `qwn9m2xp…` (NEW) |
| Incomplete out | `4kanp7za…` |
| Exit | **1**, wall **1817.3s** |

## Failure (FACT)

Same 4-line Cabal-syntax configure class as wire 6: target
`…/Cabal-syntax/src is not a module`. No OptP. H2010 ord=1 **unevaluated**.

## Verified mechanism (120900Z offline)

Production h2010 cross-store path runs `absolutize_non_optp_path_args` when
shadow `source_dirs` ≠ package cwd. 103000Z emitted **separate** `-i` and
absolutized `/…/src` into @rsp.

Offline GHC 9.8.4 repro from shadow exec_cwd:

| Form | Result |
|------|--------|
| `-i/abs/src` attached in @rsp | include path OK |
| `-i` + `/abs/src` separate in @rsp | **target `/abs/src` is not a module** |

103000Z did not apply on wire 7 because separate `-i` + path is exactly what
GHC rejects; wire 6/7 both used separate form for `-i -isrc` after 101500Z.

Fix: keep one attached `-i{abs}` token; absolutize before @rsp when shadow
exec is selected. See `2026-08-24T120900Z-…-include-isrc-attached`.
