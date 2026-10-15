<!-- SPDX-License-Identifier: Apache-2.0 -->
# Atomic-memory Java legs: parked-fixture decision (nand-impl)

STATUS: **parked-unwired**. This directory intentionally contains no
`.hs` workers and no suite registration. It records why, per name, so
the integrator can commission fixtures against real contracts instead
of inheriting speculative ones.

## Disposition

| Primop | Java leg | Fixture |
| --- | --- | --- |
| `fetchNandWordAddr#` | `AtomicNandOps.addr` + `AtomicNandCheck` (this lane) | Already parked: `tests/primops/fixtures/nand2-proof/` (25-worker differential corpus, blocked-on-nand-adoption). No duplicate authored. |
| `fetchNandIntArray#` | `AtomicNandOps.array` + `AtomicNandCheck` (this lane) | Same: covered by `nand2-proof/`. |
| `atomicCasWord8Addr#` | needs-contract (retained narrow 8/16 hold; no byte-CX sibling; B4) | None: no runnable surface; a worker would encode uncontracted witness/encoding semantics. |
| `atomicCasWord16Addr#` | needs-contract (same; no short-CX sibling) | None: same. |
| `casInt8Array#` | needs-contract (same + `ByteArray` internals private; byte offsets per vendor spec) | None: same. |
| `casInt16Array#` | needs-contract (same; 16-bit-unit offsets per vendor spec) | None: same. |
| `atomicCasAddrAddr#` | needs-contract (no atomic Addr-RMW sibling; F-A2 registration/witness contract open) | None: loss-witness and cell-registration semantics uncontracted. |
| `atomicExchangeAddrAddr#` | needs-contract (same; unconditional overwrite + registration open) | None: same. |

Vendor shapes (`primops/vendor/primops.txt.pp`): `casInt8Array#`
:2284 (byte offsets), `casInt16Array#` :2295 (16-bit-unit offsets),
`fetchNandIntArray#` :2355 (machine-word offsets),
`atomicExchangeAddrAddr#` :2422 (read barrier),
`atomicCasAddrAddr#` :2438, `atomicCasWord8Addr#` :2468,
`atomicCasWord16Addr#` :2483, `fetchNandWordAddr#` :2555.

## Lineage (bytes verified by full SHA-256 at authoring time)

- `jvm/rts/src/ghcjvm/rts/Addr.java`
  `01c68dee69ba26cd7b3340cb4332ce1e157ab7fa11c0f96a9a6734926428651b`
- `jvm/rts/src/ghcjvm/rts/ByteArrayOps.java`
  `31d45af6be76ac9cb0f195868c1091cdfaff8cbfd1c1cc5f8fe7b1a113e0e763`
- `jvm/rts/src/ghcjvm/rts/NarrowAddrCasOps.java`
  `8f7c6a2817d696097730222bf801fa68e1fa958871cf157d73b5efd0a3f80af0`
- `jvm/rts/src/ghcjvm/rts/OffAddrPointerOps.java`
  `767c46622da629f6ae84f728b72d86796e1ac6d8a1c823a01bf8ad7a8d989175`
- `jvm/rts/test/ghcjvm/rts/MutVarAtomicCheck.java`
  `6881ebeddc33022321b020693fc787f7a023d9d73dbf2ecd975e14fde01b078d`
- `jvm/rts/test/ghcjvm/rts/NarrowAddrCasCheck.java`
  `bd40d5dccc91f6d548e445102931f688486c660d8116d8d5ecd638067d12103d`
- `jvm/compiler/src/ghcjvm/compiler/OffAddrAtomicFamily.java`
  `545d18b81d49abeae86babe1afe7e5639bd45f1b5ab8168d8646d728dd7f6ddd`
  (read-only: delegation layout reference; family files untouched)
- `docs/adr/0022-bytearray-atomic-storage-ordering.md`
  `803a76c2e5e41eb39c8f6c20b7de7023e4ae2452cc2e968e32fdbdd03e0d8650`
- `primops/vendor/primops.txt.pp`
  `8ef00edb593dbc98139489c69d3f8f7d05286a3a7d2efcccaceb925911ace79a`
- `tests/primops/fixtures/nand2-proof/` (existing parked NAND corpus;
  not duplicated here)

## Constraints honoured

NEW files only (all three paths verified absent at HEAD before
authoring); no shared file touched (no Spec/family/registration/
Codegen/Loader/names/specs/generated/inventory/manifest/s2b); no
build, test, or `javac` invocation in this lane (integrator verifies);
no memory-ordering row claimed (coordinator-owned; assumptions are
recorded in `AtomicNandOps` javadoc, not decided).
