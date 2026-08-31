# Preflight — C3 bootstrap -j1 first realization (100000Z)

## Bound identity
- HEAD: `685255188bae15cb74eccc94ca7ff88a5c497bb0` (`6852551` C3 coerce -j1)
- Prior design: `2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface`
- Prior surface review: `2026-08-31T021000Z-0020-rev49-t1b-bootstrap-unique-fix-surface-review` (`implementation_permitted=true`)
- review-546; commits since review: 18 (gate not yet due)
- drv: `/nix/store/r85x55a0w4f1gi8w5rhrz05yj0ggsrj5-ghc-jvm-native-oracle-9.14.drv` (exists; re-eval match)
- expected out: `/nix/store/hm27f8b1gcd3ssbbxmrxyr649ypbh4qx-ghc-jvm-native-oracle-9.14` (**absent**)
- Prior T1b drv superseded: `amgpg9ij…` / out `w83jjgvy…` (different optp helper; not same-drv)

## Gates (serial)
- unit C3 + Unique fix-surface: OK (`serial-gates/package-unit-c3-20260831T100000Z.log`)
- `make hashes` OK
- `make check` OK + marker
- `make ready` OK + marker
- `make doctor` / `make resources` / `make review-status` captured in `preflight-raw.txt`
- No concurrent native-ghc / supervise_nix_build processes

## Envelope (Rule-14)
- offline / `--option substitute false`
- `--max-jobs 1 --cores 4`
- no `--rebuild`, no `--check` (first realization)
- wall 14400s; combined-output no-output 3600s; process-group cleanup
- preserve incomplete outs/evidence; restore any temporary wiring (none planned)

## Harvest after success
- Confirm out `hm27f8b1…` valid
- Evidence of bootstrap `-j1` coercion (wrapper argv / build log / farm wrap)
- Runtime: wall, peak_nproc, log_bytes from supervise footer
- Guard: Cabal Paths eeee; T1b Paths declared-out; L1 not altered
- Do **not** claim AC6 from one out alone

## Do not
- claim AC6; push; broaden Option A; alter L1/T1b; inject Unique flags;
  launch without AUTHORIZED + launch review `launch_permitted=true`;
  run same-drv `--check` in this package
