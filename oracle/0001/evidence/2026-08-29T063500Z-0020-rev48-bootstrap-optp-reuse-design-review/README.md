# Rev48 design review — bootstrap optp reuse (063500Z)

**Verdict: ACCEPT** — implement the exact 063000Z design.

Reuse `optp_out_stable` at `--with-build-compiler` (bootstrap 9.8.4) via
`$out/e4-bootstrap-ghc/bin/ghc` with `--no-object-determinism`. No new wrapper
file. Do not start a heavy build until a standing-auth retry package is prepared
and separately reviewed.
