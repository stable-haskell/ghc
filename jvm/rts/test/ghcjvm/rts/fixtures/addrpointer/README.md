# F-A2 addrpointer fixtures — sources only

`ReadAddrOffAddr.hs` is the `readAddrOffAddr#` reader template for the later
native/JVM differential. It is a source record only: the F-A2 bridge slice
never compiles, links, or executes it, and no GHC invocation is authorized
here. Native setup (later, coordinator-owned) may use `withCString`/`poke`
to build the pointer array; that does not authorize a JVM
`writeAddrOffAddr#`.

Compared values are strings and booleans, never native numeric addresses.
The JVM side feeds the same compiled reader from trusted RTS registered
cells only (see `AddrPointerCheck` for the runtime contract).
