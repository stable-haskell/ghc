// SPDX-License-Identifier: Apache-2.0
// Fixture shared object for the standalone liblink harness.
//
// `liblink_probe_offset` is a relocated global: calling
// `liblink_probe_add` through a dlopen handle proves the host loader
// applied runtime relocation (the ELF/Mach-O relocation leg of PR #202).
// `liblink_probe_tag` distinguishes this fixture from `probe_dup_b.c`
// for the duplicate-symbol isolation leg.
int liblink_probe_offset = 1000;
int liblink_probe_tag = 7;

int liblink_probe_add(int a, int b) {
    return a + b + liblink_probe_offset;
}
