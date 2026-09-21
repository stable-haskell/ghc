# IN-1 redo — discover roots from gcroots/auto; refuse symlink .cache

- Enumerate `$NIX_GCROOTS_AUTO` (default `/nix/var/nix/gcroots/auto`).
- Protect every auto-root target whose path lies under this tree's real `.cache`
  at any depth (no direct-child scan).
- If `.cache` is a symlink: remove only the link (IF-2).
- Fail closed on unreadable auto entries / missing auto dir (IF-3).
- Tests are tempdir-only; **never** ran `make clean` against a real tree.
