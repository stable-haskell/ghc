# 125500Z — Host bootstrap `--with-compiler` wrap design

Extend Rev48 `e4-bootstrap-ghc` farm so bootstrap `--with-compiler` is
rewritten independently of `--with-build-compiler`. Closes routing for
`host_stage1_componentsgraph_live_argv_absent`. Does not claim AC6.

See `design.json`. Heavy capture realization is a later Rule-14 package.
