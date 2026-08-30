<!-- SPDX-License-Identifier: Apache-2.0 -->
# Preflight — T1 discovery same-drv nix-build --check

- [x] First realization harvest validation_ok on out `g9glfjsy…`
- [x] HEAD 94391dd (harvest); impl 912337f
- [x] drv `37vifr7r` / baseline out present
- [x] make check green after harvest (make ready blocked on review-496 window; validation-only)
- [x] argv: `nix-build <drv> --check` (no `--rebuild`); max-jobs 1; cores 4; substitute false
- [x] caps wall 14400 / no-output 3600
- [x] independent launch review ACCEPT before AUTHORIZED
- [x] AC6 false until match; no Option A broaden; L1 untouched; no push
