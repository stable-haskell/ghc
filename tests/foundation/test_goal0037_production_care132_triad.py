#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 care132 triad: first-createAdjustor field selector.

Regression: care122 selected the type-string lane as the second
``(var ...)`` occurrence after ``createAdjustor``.  In the real
dumped shape the args are positional [var carrier, lit-label
wrapper, lit-(string "4c4c") type-string, var State#] (upstream
``adj_args`` appends the state token; MstgCodec.encodeArg), so
var occurrence 1 is the State# argument: mutating it exercised
the state-token refusal, never the type-string lane.  Positive
(+): positional mutation of carrier (var field 0) and of the
type-string as literal or as descriptor var (field 2) leaves
the other args, State# included, byte-identical and touches
only the first createAdjustor op.  Negative (-): wrong arity,
non-label wrapper, non-string/non-var type-string, and lanes
outside {0, 2} refuse loudly instead of mutating a wrong field.
Pure text selector test; no compiler needed.
"""
from __future__ import annotations
import unittest
from tests.foundation.test_goal0037_production_care122_triad import (
    adjustor_arg_kinds, adjustor_fields, swap_adjustor_field)

TGT = '(ident "main" "WrapMod" "v" "target" - 7)'
TYPESTR_LIT = '(lit (string "4c4c"))'
TYPESTR_VAR = '(var (ident - - "v" "desc" - 4))'

def op(state="s1", typestr=TYPESTR_LIT, carrier="sp",
       wrapper='(lit (label "wrapP_helper" "function"))'):
    return ('(op (foreign-static "ccall" "unsafe" "createAdjustor" t) (args '
            f'(var (ident - - "v" "{carrier}" - 0)) {wrapper} {typestr} '
            f'(var (ident - - "v" "{state}" - 1))) (reps "addr") -)')

TEXT = TGT + "\n" + op()

class Care132Selector(unittest.TestCase):
    def test_regression_typestring_lit_field_not_state_var(self):
        self.assertEqual(adjustor_arg_kinds(TEXT),
                         ["var", "lit-label", "lit-string", "var"])
        mut = swap_adjustor_field(TEXT, 2)
        fields, before = adjustor_fields(mut), adjustor_fields(TEXT)
        self.assertEqual(fields[2], f"(var {TGT})")
        self.assertNotIn('"s1"', fields[2])
        self.assertEqual(fields[3], before[3])  # State# untouched
        self.assertIn('"s1"', fields[3])
        self.assertEqual(fields[:2], before[:2])

    def test_positive_carrier_var_field(self):
        mut = swap_adjustor_field(TEXT, 0)
        fields, before = adjustor_fields(mut), adjustor_fields(TEXT)
        self.assertEqual(adjustor_arg_kinds(mut),
                         ["var", "lit-label", "lit-string", "var"])
        self.assertEqual(fields[0], f"(var {TGT})")
        self.assertEqual(fields[1:], before[1:])
        self.assertEqual(fields[2], TYPESTR_LIT)

    def test_positive_var_form_typestring_first_op_only(self):
        text = TGT + "\n" + op(typestr=TYPESTR_VAR) + "\n" + op(state="s2")
        mut = swap_adjustor_field(text, 2)
        fields, before = adjustor_fields(mut), adjustor_fields(text)
        self.assertEqual(fields[2], f"(var {TGT})")
        self.assertNotIn('"desc"', mut)
        self.assertEqual(fields[3], before[3])
        self.assertIn(op(state="s2"), mut)  # second op byte-identical

    def test_negative_malformed_shapes_refuse(self):
        three = TGT + ' (op (foreign-static "ccall" "unsafe" "createAdjustor" t) (args ' \
            '(var (ident - - "v" "sp" - 0)) (lit (label "h" "function")) ' \
            f'{TYPESTR_LIT}))'
        cases = {
            "three-args": three,
            "numeric-typestring": TGT + "\n" + op(typestr='(lit (number "int" "0"))'),
            "data-wrapper": TGT + "\n" + op(wrapper='(lit (label "h" "data"))'),
            "nulladdr-typestring": TGT + "\n" + op(typestr='(lit (null-addr))'),
        }
        for tag, bad in cases.items():
            with self.subTest(tag=tag):
                with self.assertRaises(AssertionError):
                    swap_adjustor_field(bad, 2)
        for lane in (1, 3):  # wrapper / State# are never mutation targets
            with self.assertRaises(AssertionError):
                swap_adjustor_field(TEXT, lane)

if __name__ == "__main__":
    unittest.main()
