# Pinned upstream T7689 producer decline

`T7689.hs` and `T7689.stdout` are byte-for-byte copies of GHC testsuite
revision `2c2ebfa8a18a017f023d3681efc98e6731281abd`,
`tests/primops/should_run/T7689.{hs,stdout}`. They retain the upstream GHC
license in `LICENSE`.

The official `T7689(normal)` run reached the installed compiler and failed at
the native envelope stage. The compiler reported:

> source-to-jar refused: native envelope declined fresh module; refusing with no fallback: module-envelope: declined: unsupported shape: nested case is outside the producer scope

The bounded frontend capture used the same pinned frontend at `-O0`, the
original source basename, and the installed `module-envelope`. The exact
138,719-byte JSTG document is retained as `T7689.jstg.json`; its hash and
capture flags, source/tool bindings, and diagnostic controller references are
in `T7689.jstg.provenance.json`. Raw command outputs remain in the original
capture at `/private/tmp/jvm-ghc-0029-admitted/shell-tmp/T7689-frontend-shape-1`.
The checked-in JSTG is source-shape input only, not an envelope or runtime pass.

The first producer-rejected AST is in top-level binding `main`: its outer
`case` scrutinizes `GHC.Internal.Enum.maxBound` and has an `I#` alternative;
that alternative's RHS is another `case`, scrutinizing
`GHC.Internal.Enum.minBound`, also with an `I#` alternative. This matches the
source's `maxI#` and `minI#` strict unboxing bindings (lines 69–72), reached
by the first two `print` expressions. The producer's `headParts` accepts one
straight-line head and rejects the nested `AstCase` in that alternative RHS.
The exact serialized AST path and relevant AST fields are in `evidence.json`.

`nested-case-minimal.hs` is a source-level reduction of this AST shape. It
is a **hypothesis**, not a verified reproducer: this diagnostic window
captured the original upstream module and passed that document to the native
envelope once. The minimal source has not been compiled or envelope-checked.
Use the original pinned case and captured JSTG as the verified regression
input until a bounded follow-up confirms the reduction.

This result establishes a current producer-scope limitation. It does not
establish a backend defect or successful native/JVM execution.
