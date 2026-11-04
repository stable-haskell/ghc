/* SPDX-License-Identifier: Apache-2.0 */
#ifndef GHC_JVM_HSFFI_H
#define GHC_JVM_HSFFI_H

#include <float.h>
#include <stdint.h>

#if defined(__cplusplus)
extern "C" {
#endif

typedef uint32_t HsChar;
typedef int64_t HsInt;
typedef int8_t HsInt8;
typedef int16_t HsInt16;
typedef int32_t HsInt32;
typedef int64_t HsInt64;
typedef uint64_t HsWord;
typedef uint8_t HsWord8;
typedef uint16_t HsWord16;
typedef uint32_t HsWord32;
typedef uint64_t HsWord64;
typedef float HsFloat;
typedef double HsDouble;
typedef int64_t HsBool;
typedef void *HsPtr;
typedef void (*HsFunPtr)(void);
typedef void *HsStablePtr;

#define HS_CHAR_MIN 0
#define HS_CHAR_MAX 0x10FFFF

#define HS_BOOL_FALSE 0
#define HS_BOOL_TRUE 1
#define HS_BOOL_MIN HS_BOOL_FALSE
#define HS_BOOL_MAX HS_BOOL_TRUE

#define HS_INT_MIN INT64_MIN
#define HS_INT_MAX INT64_MAX
#define HS_WORD_MAX UINT64_MAX

#define HS_INT8_MIN INT8_MIN
#define HS_INT8_MAX INT8_MAX
#define HS_INT16_MIN INT16_MIN
#define HS_INT16_MAX INT16_MAX
#define HS_INT32_MIN INT32_MIN
#define HS_INT32_MAX INT32_MAX
#define HS_INT64_MIN INT64_MIN
#define HS_INT64_MAX INT64_MAX
#define HS_WORD8_MAX UINT8_MAX
#define HS_WORD16_MAX UINT16_MAX
#define HS_WORD32_MAX UINT32_MAX
#define HS_WORD64_MAX UINT64_MAX

#define HS_FLOAT_RADIX FLT_RADIX
#define HS_FLOAT_ROUNDS FLT_ROUNDS
#define HS_FLOAT_EPSILON FLT_EPSILON
#define HS_FLOAT_DIG FLT_DIG
#define HS_FLOAT_MANT_DIG FLT_MANT_DIG
#define HS_FLOAT_MIN FLT_MIN
#define HS_FLOAT_MIN_EXP FLT_MIN_EXP
#define HS_FLOAT_MIN_10_EXP FLT_MIN_10_EXP
#define HS_FLOAT_MAX FLT_MAX
#define HS_FLOAT_MAX_EXP FLT_MAX_EXP
#define HS_FLOAT_MAX_10_EXP FLT_MAX_10_EXP

#define HS_DOUBLE_RADIX DBL_RADIX
#define HS_DOUBLE_ROUNDS DBL_ROUNDS
#define HS_DOUBLE_EPSILON DBL_EPSILON
#define HS_DOUBLE_DIG DBL_DIG
#define HS_DOUBLE_MANT_DIG DBL_MANT_DIG
#define HS_DOUBLE_MIN DBL_MIN
#define HS_DOUBLE_MIN_EXP DBL_MIN_EXP
#define HS_DOUBLE_MIN_10_EXP DBL_MIN_10_EXP
#define HS_DOUBLE_MAX DBL_MAX
#define HS_DOUBLE_MAX_EXP DBL_MAX_EXP
#define HS_DOUBLE_MAX_10_EXP DBL_MAX_10_EXP

/* RTS entry points provided by the GHC-JVM runtime stub driver
   (native-hs/classfile-writer/StockTestsuiteHc.hs emits no-op
   hs_init/hs_exit and a forwarding hs_try_putmvar into the test
   dylib; MallocOps publishes the live upcall targets at link/load). */
extern void hs_init(int *argc, char **argv[]);
extern void hs_exit(void);
extern void hs_try_putmvar(int capability, HsStablePtr mvar);

#if defined(__cplusplus)
}
#endif

#endif /* GHC_JVM_HSFFI_H */
