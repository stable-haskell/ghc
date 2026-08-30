<!-- SPDX-License-Identifier: Apache-2.0 -->
# Mechanism study — stage1 Mach-O residual

## Method
Deterministic tooling only on preserved outs (`w83jjgvy…` vs `rrg5ni7q…` mirror):
Mach-O section walk, symbol tables, relocation tables, byte-range classification.
No nix/compiler edit. No rebuild.

## Facts (labeled)
1. **Section payloads identical** across all 20 studied objects (`section_payload_identical_count=20`).
2. Prior `payload_or_codegen` classification therefore includes cases whose residual is **metadata** (symbol names / reloc symbolnums), not `__text` instruction bytes.
3. **Dominant class** `stage1_ncg_local_unique_label_spelling_nondet`: same `(sect,value)` locals with different `_L…` / `_i…_str` spellings; objects equal after unique-name normalization (15/20).
4. **Secondary class** `stage1_data_reloc_stable_target_pair_swap`: adjacent `__DATA,__data` reloc slots exchange two **stable** external closures while section bytes stay zero/identical (4/20; Message.o is the 2-byte exemplar).
5. HSCabal aggregate object mixes both (unique spellings + many stable reloc swaps); section payload still identical.

## Hypotheses (not decisions)
- Unique-label class may share an NCG UniqSupply / label-allocation order root.
- Stable DATA reloc swaps may share an unordered emission/iteration root over static references; may be independent of UniqSupply.

## Rejected as residual root (this sample)
- UUID / code-signature-only.
- Embedded scratch/store-path sticky in object payloads.
- Different instruction streams in `__text` for the studied set.

## Decision status
`single_causal_lever_proven=false`. `implementation_permitted=false`. `heavy_build_permitted=false`. AC6 false.
