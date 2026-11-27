-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE CPP #-}
-- Parity fixture: #if expression battery.  POSITIVE+ corpus case.
#if 0x10 == 16
i1 = 1
#endif
#if 010 == 8
i2 = 1
#endif
#if 10UL == 10
i3 = 1
#endif
#if 0b101 == 5
i4 = 1
#endif
#if 'a' == 97
i5 = 1
#endif
#if '\n' == 10
i6 = 1
#endif
#if 'ab' == 0x6162
i7 = 1
#endif
#if (2+3)*4 == 20
i8 = 1
#endif
#if 1 ? 2 : 3
i9 = 1
#endif
#if 0 ? 2 : 3
i10 = 1
#endif
#if 1 << 4 == 16
i11 = 1
#endif
#if ~0 == -1
i12 = 1
#endif
#if -5 / 2 == -2
i13 = 1
#endif
#if -5 % 2 == -1
i14 = 1
#endif
#if 1 || 0 && 0
i15 = 1
#endif
#if (7 & 3) == 3 && (7 | 8) == 15 && (7 ^ 3) == 4
i16 = 1
#endif
#if UNDEFINED_NAME_XYZ == 0
i17 = 1
#endif
#if !(0)
i18 = 1
#endif
