# Comm normalization spec (design, revised)

Addresses 094600Z **P1-01** (store-path comm breaks `_daemon_comm`).

## Finite exact basename allowlist

No prefix regex, no suffix heuristics. A comm value is a Nix worker **only** when its normalized basename is exactly one of:

```
nix
nix-build
nix-daemon
```

`ALLOWED_NIX_COMM_BASENAMES` is this closed frozenset.

## Nix store hash alphabet

Store-path extraction requires a **32-character** hash drawn only from the Nix base32 alphabet:

```
0123456789abcdfghijklmnpqrsvwxyz
```

Exported as `NIX_BASE32_ALPHABET`. Letters **e**, **o**, **u**, and **t** are excluded from the alphabet and must reject a path comm. Uppercase hash characters reject.

## Literal comm

When `raw` equals an allowlist member exactly (no `/`), return that basename unchanged.

## Store-path comm

Accept basename extraction **only** when the full path matches:

```
^/nix/store/[0123456789abcdfghijklmnpqrsvwxyz]{32}-[^/]+/bin/(?P<basename>[^/]+)$
```

Rules:

- Hash segment is exactly **32** characters from `NIX_BASE32_ALPHABET`.
- Name segment after `-` is non-empty.
- Exactly one `/bin/` immediately before the basename; no extra path components.
- Extracted `basename` must be exactly in `ALLOWED_NIX_COMM_BASENAMES`.
- Reject `..`, trailing slashes, duplicate `/bin/` segments, short/long hashes, any hash char outside the alphabet, uppercase hash chars.

Near-misses fail because the basename is not in the allowlist or the path shape is invalid.

## `normalize_nix_comm(raw: str) -> str | None`

| Input | Result |
|-------|--------|
| `nix-daemon` | `nix-daemon` |
| `/nix/store/8hzncq3haxk8l16y480hrxkhrap926px-nix-2.35.2/bin/nix-daemon` | `nix-daemon` |
| `/tmp/evil/bin/nix-daemon` | `None` |
| `/nix/store/abc-nix/bin/nix-daemon` | `None` (hash too short) |
| `/nix/store/eeee…(32 e)…-nix/bin/nix-daemon` | `None` (e not in alphabet) |
| `/nix/store/8HZNCQ3…/bin/nix-daemon` | `None` (uppercase hash) |
| `/nix/store/…/bin/nix-daemon-evil` | `None` (not in allowlist) |
| `/nix/store/…/bin/evil-nix-daemon` | `None` (not in allowlist) |

## `is_nix_worker_comm(raw: str) -> bool`

True iff `normalize_nix_comm(raw)` is not `None`.
