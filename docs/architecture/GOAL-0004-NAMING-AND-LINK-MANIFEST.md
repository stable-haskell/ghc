<!-- SPDX-License-Identifier: Apache-2.0 -->
# Goal 0004 step 2 — deterministic naming and the symbol/link manifest

Criteria for implementation sequence item 2. Governor-owned: this fixes the
*rules*, and the implementation follows them. Frozen before the code exists,
per `docs/testing/GOAL-0004-FREEZE.md`.

Serves **AC2** (byte-identical repeated builds) and **AC5** (cross-module
symbols resolve deterministically; missing, duplicate and profile mismatch fail
with precise diagnostics).

## 1. Names derive from JSTG identity, and from nothing else

v1 defines **exactly one identity scheme**: `scheme=module.occ`
(`validate.SCHEME`, enforced by R2.3). Every generated name is a **pure
function of that identity plus the frozen profile** — never of:

* iteration order of a dict or set,
* filesystem order or `readdir` order,
* absolute paths, temp directories, hostname, pid, user, or timestamp,
* the order modules were presented to the backend.

**Rationale, from measurement.** R3.5 exists because a bundle carried a build
path; `LEAKY` enumerates six arms — slash, backslash, `pid=`, `pid N`,
`hostname=`, ISO timestamp — precisely because each was seen. A generated class
name is the same surface one layer down, and AC2 fails the moment one of these
reaches it.

## 2. The mapping is total, injective, and reversible

* **Total** — every admitted JSTG identity maps to a name. There is no
  fallback, no "unnameable" case, no hash-on-collision path. A collision is a
  **bug in the mapping**, not a runtime condition to recover from.
* **Injective** — distinct identities never collide. This is asserted by the
  manifest (§3), not assumed.
* **Reversible** — the identity is recoverable from the name, so a diagnostic
  can name the Haskell entity rather than the mangled symbol. AC5 requires
  *precise* diagnostics.

## 3. The link manifest is the authority, and it is checked both directions

The manifest records, for every emitted class and member: the JSTG identity,
the generated name, the shard index (§4 of the IR freeze), and the profile
digest.

Three assertions, each with a **control observed failing** before it is trusted
(0004 freeze §4):

| assertion | the failure it must catch |
|---|---|
| every identity in the validated bundle appears exactly once | **missing** symbol |
| every generated name appears exactly once | **duplicate** symbol |
| every entry's profile digest equals the frozen profile | **profile mismatch** |

**Both directions.** Goal 0003 recorded nine findings of one shape — an
enumerated set standing in for a property, checked in one direction only. A
manifest that is a subset of the bundle, or a bundle that is a subset of the
manifest, is a defect; asserting only `manifest ⊆ bundle` would miss the
second.

## 4. Determinism is claimed with an N and a bound

AC2 is a determinism claim, so per the 0004 freeze §3 it carries its N. The
build is run **N times from clean**, and the claim is *"0 variations in N
builds, bounding the variation rate at ~3/N"* — never "deterministic"
unqualified. Goal 0001's corpus is frozen on exactly this basis at N=40.

**The comparison is byte-level over the emitted classes**, not over a summary:
a digest of a digest can agree while the bytes differ, and this project has
already recorded a guard that held by arithmetic.

## 5. What this does NOT decide

Per the freeze's rule that uncovered dimensions are declared when the
instrument lands, not discovered later:

* the concrete name **encoding** (character set, escaping, length policy) —
  fixed by the implementation and then pinned by the manifest;
* the module→class **partitioning function**, beyond that it is a function of
  identity and profile only;
* the profile digest's construction, which is Goal 0000's pin surface;
* anything about emission order **within** a class, which AC2 constrains by
  outcome rather than by rule.
