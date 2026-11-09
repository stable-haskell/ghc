# TODO

## Compiler driver

The design is [`docs/architecture/UNIFIED-DESIGN.md`](docs/architecture/UNIFIED-DESIGN.md).

That document is the target shape for this compiler: `jvm-unknown-java25-ghc` is the configure-time GHC for that triple, JSTG is a pipeline phase the driver can dump and read back, the daemon is a mode of `ghc`, and ABI-incompatible bindists are separate compilers. Library `.class` and `.java` files are the proposed `jvm-sources` field, with both Cabal spellings recorded there. It is a design, not a change that has landed in GHC's own `Main`. The programs that exist today remain `ghc-jvm-frontend` and `jvm-unknown-java25-ghc`.

This GHC is built with cabal-install. Hadrian is a legacy build system and is not a work item. Do not express a task here as a Hadrian flag or a Hadrian target.
