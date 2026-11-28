// SPDX-License-Identifier: Apache-2.0
// Second fixture exporting the SAME symbol name as probe_dup_a.c with a
// different value. Under RTLD_LOCAL both handles coexist and each
// resolves to its own definition (duplicate-symbol isolation leg).
int liblink_dup_value(void) {
    return 111;
}
int liblink_probe_tag = 71;
