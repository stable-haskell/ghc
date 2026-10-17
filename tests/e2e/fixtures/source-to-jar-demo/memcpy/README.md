# memcpy source-to-JAR demo fixture

Purpose: exercise the actual C `memcpy` symbol through an `IO` path, in the
style of the `cstring-length` fixture. The program declares the exact foreign
import GHC itself uses, copies five explicit numeric bytes (`hello`) with it,
reads the destination back, and emits the result through `Handle`/Text `IO`
writes (which route through the same C `memcpy` via `copyToRawBuffer` on
native GHC).

Pinned declarations mirrored (read-only sources):

- `libraries/ghc-internal/src/GHC/Internal/IO/Handle/Text.hs:1181`
  `foreign import ccall unsafe "memcpy"`,
  `memcpy :: Ptr a -> Ptr a -> CSize -> IO (Ptr ())`
- `libraries/ghc-internal/src/GHC/Internal/Event/Array.hs:324`
  `foreign import ccall unsafe "string.h memcpy"`,
  `memcpy :: Ptr a -> Ptr a -> CSize -> IO (Ptr a)`

The fixture mirrors the `Text.hs` spelling exactly.

Source SHA256 (`memcpy/Main.hs`):

```text
c6d69c87a2089ff86a5c9de2b1007fc8a3c3377c43c5e5dfeb17e6fa62293884
```

Expected stdout bytes (exact):

```text
hello\n532\nmemcpy-ok\n
```

i.e. `b"hello\n532\nmemcpy-ok\n"` (104+101+108+108+111 = 532).

Pinned native GHC identity: binary
SHA256 `4239868a66604cbcc4ee3d7e080fbd3a26d6a2afa0a864873ee7911d4e6cb483`.

Note: the installed-JVM behavior legs need integrator-owned `memcpy`
admission (`jvm/compiler/src/ghcjvm/compiler/Admission.java` currently
refuses `memcpy`; only `memmove` is admitted). Until that shared
admission/Codegen/Loader wiring lands, the behavior legs report
`BLOCKED-ON-SHARED` instead of passing.
