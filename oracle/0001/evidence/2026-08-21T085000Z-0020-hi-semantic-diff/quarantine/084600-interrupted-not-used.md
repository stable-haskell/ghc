<!-- SPDX-License-Identifier: Apache-2.0 -->
# QUARANTINE — 084600 CI-stage-topology dir is not evidence

`oracle/0001/evidence/2026-08-21T084600Z-0020-ci-stage-topology/` was
started under an operator request that **misnamed** the branch
`ghc-9.14`. Workflow SHA resolution for `stable-ghc-9.14` was **not**
recorded before that directory was created.

This slice does **not** use 084600 as GitHub CI evidence.

Facts about that directory (inspection after SHA record, not as a
source of truth):

- `ci/` is empty (no workflow files fetched)
- `sources/ci.yml.build-step.yml` mentions `stable-ghc-9.14` only
- Makefile/Settings excerpts were copied from the pinned ghc-src, not
  from branch `ghc-9.14`

The directory stays **uncommitted**. CI comparison for this slice uses
only `ci-secondary/` bound to `stable-ghc-9.14` @ `2c2ebfa8`.
