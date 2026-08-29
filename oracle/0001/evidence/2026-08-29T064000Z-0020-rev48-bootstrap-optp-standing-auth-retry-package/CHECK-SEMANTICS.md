# Check semantics (Rev48)

1. First action after AUTHORIZED: **new** offline realization of Rev48 recipe.
2. Do **not** `nix-build --check` pre-Rev48 drv `4q5aj1ps…`.
3. After one successful Rev48 out exists, a **separate** standing-auth package
   may authorize one same-drv `--check` (not wire 20).
