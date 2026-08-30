# Preflight — T1b allowlist first realization (195500Z)

## Bound identity
- HEAD: `00a047e` (T1b implement)
- review-546 present; commits since review: 1
- drv: `/nix/store/amgpg9ijrzhq09glqb9wbrih4r93vi51-ghc-jvm-native-oracle-9.14.drv`
- expected out: `/nix/store/w83jjgvypphqld50ansn57lb6jmv5xx4-ghc-jvm-native-oracle-9.14` (absent)

## Gates
- `make check` OK (serial-gates/package-make-check-20260830T195500Z.log)
- `make ready` OK (serial-gates/package-make-ready-20260830T195500Z.log)
- Unit T1b tests green; Option A / L1 untouched

## Envelope (Rule-14)
- offline / `--option substitute false`
- `--max-jobs 1 --cores 4`
- no `--rebuild`, no `--check` (first realization)
- wall 14400s; no-output 3600s; process-group cleanup

## Do not
- claim AC6; push; broaden Option A; alter L1; launch without AUTHORIZED + launch review ACCEPT
