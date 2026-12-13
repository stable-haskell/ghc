# jarasm fixtures (JarAsmCheck)

Byte-exact inputs for the executable-JAR assembler checks. The
`entry.*.json` files are canonical JSON with no trailing newline (a trailing
byte would itself be refused); `asset.txt` keeps its trailing newline to
prove verbatim native passthrough.

- `entry.good.json`: the frozen example bytes (root Ident, no `ord`, no
  `target`).
- `entry.mainis.json`: `-main-is Other.start` shape (`declaring_module`
  `Other`, `io` false; the root Ident is unchanged).
- `entry.bad.*.json`: one violated rule each (corrupt bytes, wrong schema,
  unknown top-level key, root `ord`, empty field, wrong `ns`, wrong entity,
  wrong unit, `target` member refused as an unknown key).
- `link.sample.json`: opaque per-module link manifest for passthrough.
- `native.sample.json`: opaque native manifest for passthrough.
- `asset.txt`: opaque native asset bytes for passthrough.

## Real pinned dependency (not a source fixture)

The real-dependency leg assembles the pinned Bouncy Castle provider
(org.bouncycastle:bcprov-jdk18on:1.83, 8492458 bytes,
SHA-256 `82cf3a2a...d8daaafb`, full pin asserted by JarAsmCheck
before use). The jar is a build input resolved at run time — an explicit
`depJar` argument, else `$BUILD_ROOT/deps/bcprov-jdk18on-1.83.jar` (or
`.build/deps/` when `BUILD_ROOT` is unset) — and must never be copied
into this directory. When the jar is absent the leg skips loudly instead
of passing silently. License: MIT-style, Copyright (c) 2000-2023 The
Legion of the Bouncy Castle Inc.; complete text in
`nix/bcprov-1.83.LICENSE.txt`, and `org/bouncycastle/LICENSE.class`
inside the jar is preserved byte-exactly through assembly
(check-pinned). A signed multi-release jar: 5824 classes incl 1240
under `META-INF/versions/`, one versioned `module-info.class`, and
`BC2048KE.SF`/`.DSA` signing material — the merge rules (admit
versioned classes, strip stale signatures and module descriptors,
replace the manifest) are documented on JarAsm and pinned against this
file.
