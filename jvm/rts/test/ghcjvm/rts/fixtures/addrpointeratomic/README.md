# F-A2 addrpointeratomic fixtures — sources only

`AtomicCasAddrAddr.hs` is the `atomicCasAddrAddr#` /
`atomicExchangeAddrAddr#` reader template for the later native/JVM
differential. It is a source record only: this slice never compiles,
links, or executes it, and no GHC invocation is authorized here. Native
setup (later, coordinator-owned) may use `withCString`/`poke` to build
the pointer cell plus distinct targets; that does not authorize a JVM
pointer-word fabricator.

Compared values are small tags read back through the winning pointer
plus win/lose booleans — never native numeric addresses. The JVM side
feeds the same compiled reader from trusted RTS registered cells only:
the zero word maps to `nullAddr#`, a registered cell whose bits match
reconstructs, and anything else refuses (see `AddrPointerAtomicCheck`
for the runtime contract and `AddrPointerAtomicLitmusCheck` for the
contention shape).
