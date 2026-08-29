# Rev48 design — bootstrap optp reuse (063000Z)

Reuse existing `optp_out_stable` at the stage1 **bootstrap** GHC boundary
(`--with-build-compiler`), with `--no-object-determinism` so GHC 9.8.4 never
sees `-fobject-determinism`. No new wrapper file.

Local proof (`local-proof.json`): unwrapped two fake outs → unequal flag
hashes; same argv through existing transform with OBJDET stripped → equal
hashes; non-path options preserved.

Implement only after independent design review ACCEPT.
