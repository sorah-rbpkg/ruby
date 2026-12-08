#include <limits.h>
#include "ruby/ruby.h"
#ifdef HAVE_STDINT_H
# include <stdint.h>
#endif
#ifdef HAVE_INTTYPES_H
# include <stdint.h>
#endif
#ifdef HAVE_FLOAT_H
# include <float.h>
#endif

/*
 * Document-const: LIMITS
 *
 * A Hash with the bounds of numeric types available to the \C compiler
 * used to build Ruby. To access this constant, first run
 * <code>require 'rbconfig/sizeof'</code>.
 *
 *    require 'rbconfig/sizeof'
 *    RUBY_PLATFORM # => "x64-mingw-ucrt"
 *    RbConfig::LIMITS.fetch_values('FIXNUM_MAX', 'LONG_MAX')
 *    # => [1073741823, 2147483647]
 *
 */

void
Init_limits(void)
{
    VALUE h = rb_hash_new();
    VALUE mRbConfig = rb_define_module("RbConfig");
    rb_define_const(mRbConfig, "LIMITS", h);

#ifdef HAVE_LONG_LONG
#ifndef ULLONG_MAX
#define ULLONG_MAX ((unsigned LONG_LONG)LLONG_MAX*2+1)
#endif
#define MAX2NUM(name) ULL2NUM(name ## _MAX)
#define MIN2NUM(name)  LL2NUM(name ## _MIN)
#else
#define MAX2NUM(name) ULONG2NUM(name ## _MAX)
#define MIN2NUM(name)  LONG2NUM(name ## _MIN)
#endif
#define DEFINE(k, v) rb_hash_aset(h, rb_usascii_str_new_lit(#k), v)
#define DEFINE_MAX(k) DEFINE(k ## _MAX, MAX2NUM(k))
#define DEFINE_MIN(k) DEFINE(k ## _MIN, MIN2NUM(k))

#ifdef FIXNUM_MAX
    DEFINE_MAX(FIXNUM);
#endif
#ifdef FIXNUM_MIN
    DEFINE_MIN(FIXNUM);
#endif
#ifdef RB_LEN_MAX
    DEFINE_MAX(RB_LEN);
#endif
#ifdef RB_LEN_MIN
    DEFINE_MIN(RB_LEN);
#endif
#ifdef RB_ULEN_MAX
    DEFINE_MAX(RB_ULEN);
#endif
#ifdef RB_ULEN_MIN
    DEFINE_MIN(RB_ULEN);
#endif
#ifdef CHAR_MAX
    DEFINE_MAX(CHAR);
#endif
#ifdef CHAR_MIN
    DEFINE_MIN(CHAR);
#endif
#ifdef SCHAR_MAX
    DEFINE_MAX(SCHAR);
#endif
#ifdef SCHAR_MIN
    DEFINE_MIN(SCHAR);
#endif
#ifdef UCHAR_MAX
    DEFINE_MAX(UCHAR);
#endif
#ifdef UCHAR_MIN
    DEFINE_MIN(UCHAR);
#endif
#ifdef WCHAR_MAX
    DEFINE_MAX(WCHAR);
#endif
#ifdef WCHAR_MIN
    DEFINE_MIN(WCHAR);
#endif
#ifdef SHRT_MAX
    DEFINE_MAX(SHRT);
#endif
#ifdef SHRT_MIN
    DEFINE_MIN(SHRT);
#endif
#ifdef USHRT_MAX
    DEFINE_MAX(USHRT);
#endif
#ifdef USHRT_MIN
    DEFINE_MIN(USHRT);
#endif
#ifdef INT_MAX
    DEFINE_MAX(INT);
#endif
#ifdef INT_MIN
    DEFINE_MIN(INT);
#endif
#ifdef UINT_MAX
    DEFINE_MAX(UINT);
#endif
#ifdef UINT_MIN
    DEFINE_MIN(UINT);
#endif
#ifdef LONG_MAX
    DEFINE_MAX(LONG);
#endif
#ifdef LONG_MIN
    DEFINE_MIN(LONG);
#endif
#ifdef ULONG_MAX
    DEFINE_MAX(ULONG);
#endif
#ifdef ULONG_MIN
    DEFINE_MIN(ULONG);
#endif
#ifdef LLONG_MAX
    DEFINE_MAX(LLONG);
#endif
#ifdef LLONG_MIN
    DEFINE_MIN(LLONG);
#endif
#ifdef ULLONG_MAX
    DEFINE_MAX(ULLONG);
#endif
#ifdef ULLONG_MIN
    DEFINE_MIN(ULLONG);
#endif
#ifdef INT8_MAX
    DEFINE_MAX(INT8);
#endif
#ifdef INT8_MIN
    DEFINE_MIN(INT8);
#endif
#ifdef UINT8_MAX
    DEFINE_MAX(UINT8);
#endif
#ifdef UINT8_MIN
    DEFINE_MIN(UINT8);
#endif
#ifdef INT_LEAST8_MAX
    DEFINE_MAX(INT_LEAST8);
#endif
#ifdef INT_LEAST8_MIN
    DEFINE_MIN(INT_LEAST8);
#endif
#ifdef UINT_LEAST8_MAX
    DEFINE_MAX(UINT_LEAST8);
#endif
#ifdef UINT_LEAST8_MIN
    DEFINE_MIN(UINT_LEAST8);
#endif
#ifdef INT_FAST8_MAX
    DEFINE_MAX(INT_FAST8);
#endif
#ifdef INT_FAST8_MIN
    DEFINE_MIN(INT_FAST8);
#endif
#ifdef UINT_FAST8_MAX
    DEFINE_MAX(UINT_FAST8);
#endif
#ifdef UINT_FAST8_MIN
    DEFINE_MIN(UINT_FAST8);
#endif
#ifdef INT16_MAX
    DEFINE_MAX(INT16);
#endif
#ifdef INT16_MIN
    DEFINE_MIN(INT16);
#endif
#ifdef UINT16_MAX
    DEFINE_MAX(UINT16);
#endif
#ifdef UINT16_MIN
    DEFINE_MIN(UINT16);
#endif
#ifdef INT_LEAST16_MAX
    DEFINE_MAX(INT_LEAST16);
#endif
#ifdef INT_LEAST16_MIN
    DEFINE_MIN(INT_LEAST16);
#endif
#ifdef UINT_LEAST16_MAX
    DEFINE_MAX(UINT_LEAST16);
#endif
#ifdef UINT_LEAST16_MIN
    DEFINE_MIN(UINT_LEAST16);
#endif
#ifdef INT_FAST16_MAX
    DEFINE_MAX(INT_FAST16);
#endif
#ifdef INT_FAST16_MIN
    DEFINE_MIN(INT_FAST16);
#endif
#ifdef UINT_FAST16_MAX
    DEFINE_MAX(UINT_FAST16);
#endif
#ifdef UINT_FAST16_MIN
    DEFINE_MIN(UINT_FAST16);
#endif
#ifdef INT32_MAX
    DEFINE_MAX(INT32);
#endif
#ifdef INT32_MIN
    DEFINE_MIN(INT32);
#endif
#ifdef UINT32_MAX
    DEFINE_MAX(UINT32);
#endif
#ifdef UINT32_MIN
    DEFINE_MIN(UINT32);
#endif
#ifdef INT_LEAST32_MAX
    DEFINE_MAX(INT_LEAST32);
#endif
#ifdef INT_LEAST32_MIN
    DEFINE_MIN(INT_LEAST32);
#endif
#ifdef UINT_LEAST32_MAX
    DEFINE_MAX(UINT_LEAST32);
#endif
#ifdef UINT_LEAST32_MIN
    DEFINE_MIN(UINT_LEAST32);
#endif
#ifdef INT_FAST32_MAX
    DEFINE_MAX(INT_FAST32);
#endif
#ifdef INT_FAST32_MIN
    DEFINE_MIN(INT_FAST32);
#endif
#ifdef UINT_FAST32_MAX
    DEFINE_MAX(UINT_FAST32);
#endif
#ifdef UINT_FAST32_MIN
    DEFINE_MIN(UINT_FAST32);
#endif
#ifdef INT64_MAX
    DEFINE_MAX(INT64);
#endif
#ifdef INT64_MIN
    DEFINE_MIN(INT64);
#endif
#ifdef UINT64_MAX
    DEFINE_MAX(UINT64);
#endif
#ifdef UINT64_MIN
    DEFINE_MIN(UINT64);
#endif
#ifdef INT_LEAST64_MAX
    DEFINE_MAX(INT_LEAST64);
#endif
#ifdef INT_LEAST64_MIN
    DEFINE_MIN(INT_LEAST64);
#endif
#ifdef UINT_LEAST64_MAX
    DEFINE_MAX(UINT_LEAST64);
#endif
#ifdef UINT_LEAST64_MIN
    DEFINE_MIN(UINT_LEAST64);
#endif
#ifdef INT_FAST64_MAX
    DEFINE_MAX(INT_FAST64);
#endif
#ifdef INT_FAST64_MIN
    DEFINE_MIN(INT_FAST64);
#endif
#ifdef UINT_FAST64_MAX
    DEFINE_MAX(UINT_FAST64);
#endif
#ifdef UINT_FAST64_MIN
    DEFINE_MIN(UINT_FAST64);
#endif
#ifdef INT128_MAX
    DEFINE_MAX(INT128);
#endif
#ifdef INT128_MIN
    DEFINE_MIN(INT128);
#endif
#ifdef UINT128_MAX
    DEFINE_MAX(UINT128);
#endif
#ifdef UINT128_MIN
    DEFINE_MIN(UINT128);
#endif
#ifdef INTMAX_MAX
    DEFINE_MAX(INTMAX);
#endif
#ifdef INTMAX_MIN
    DEFINE_MIN(INTMAX);
#endif
#ifdef UINTMAX_MAX
    DEFINE_MAX(UINTMAX);
#endif
#ifdef UINTMAX_MIN
    DEFINE_MIN(UINTMAX);
#endif
#ifdef INTPTR_MAX
    DEFINE_MAX(INTPTR);
#endif
#ifdef INTPTR_MIN
    DEFINE_MIN(INTPTR);
#endif
#ifdef UINTPTR_MAX
    DEFINE_MAX(UINTPTR);
#endif
#ifdef UINTPTR_MIN
    DEFINE_MIN(UINTPTR);
#endif
#ifdef SSZIE_MAX
    DEFINE_MAX(SSZIE);
#endif
#ifdef SSZIE_MIN
    DEFINE_MIN(SSZIE);
#endif
#ifdef SIZE_MAX
    DEFINE_MAX(SIZE);
#endif
#ifdef SIZE_MIN
    DEFINE_MIN(SIZE);
#endif
#ifdef PTRDIFF_MAX
    DEFINE_MAX(PTRDIFF);
#endif
#ifdef PTRDIFF_MIN
    DEFINE_MIN(PTRDIFF);
#endif

#ifdef FLT_RADIX
    DEFINE(FLT_RADIX, LONG2NUM(FLT_RADIX));
#endif
#ifdef FLT_ROUNDS
    DEFINE(FLT_ROUNDS, LONG2NUM(FLT_ROUNDS));
#endif
#ifdef FLT_EVAL_METHOD
    DEFINE(FLT_EVAL_METHOD, LONG2NUM(FLT_EVAL_METHOD));
#endif
#ifdef FLT_MANT_DIG
    DEFINE(FLT_MANT_DIG, LONG2NUM(FLT_MANT_DIG));
#endif
#ifdef DBL_MANT_DIG
    DEFINE(DBL_MANT_DIG, LONG2NUM(DBL_MANT_DIG));
#endif
#ifdef LDBL_MANT_DIG
    DEFINE(LDBL_MANT_DIG, LONG2NUM(LDBL_MANT_DIG));
#endif
#ifdef FLT_DIG
    DEFINE(FLT_DIG, LONG2NUM(FLT_DIG));
#endif
#ifdef DBL_DIG
    DEFINE(DBL_DIG, LONG2NUM(DBL_DIG));
#endif
#ifdef LDBL_DIG
    DEFINE(LDBL_DIG, LONG2NUM(LDBL_DIG));
#endif
#ifdef FLT_MIN_EXP
    DEFINE(FLT_MIN_EXP, LONG2NUM(FLT_MIN_EXP));
#endif
#ifdef DBL_MIN_EXP
    DEFINE(DBL_MIN_EXP, LONG2NUM(DBL_MIN_EXP));
#endif
#ifdef LDBL_MIN_EXP
    DEFINE(LDBL_MIN_EXP, LONG2NUM(LDBL_MIN_EXP));
#endif
#ifdef FLT_MIN_10_EXP
    DEFINE(FLT_MIN_10_EXP, LONG2NUM(FLT_MIN_10_EXP));
#endif
#ifdef DBL_MIN_10_EXP
    DEFINE(DBL_MIN_10_EXP, LONG2NUM(DBL_MIN_10_EXP));
#endif
#ifdef LDBL_MIN_10_EXP
    DEFINE(LDBL_MIN_10_EXP, LONG2NUM(LDBL_MIN_10_EXP));
#endif
#ifdef FLT_MAX_EXP
    DEFINE(FLT_MAX_EXP, LONG2NUM(FLT_MAX_EXP));
#endif
#ifdef DBL_MAX_EXP
    DEFINE(DBL_MAX_EXP, LONG2NUM(DBL_MAX_EXP));
#endif
#ifdef LDBL_MAX_EXP
    DEFINE(LDBL_MAX_EXP, LONG2NUM(LDBL_MAX_EXP));
#endif
#ifdef FLT_MAX_10_EXP
    DEFINE(FLT_MAX_10_EXP, LONG2NUM(FLT_MAX_10_EXP));
#endif
#ifdef DBL_MAX_10_EXP
    DEFINE(DBL_MAX_10_EXP, LONG2NUM(DBL_MAX_10_EXP));
#endif
#ifdef LDBL_MAX_10_EXP
    DEFINE(LDBL_MAX_10_EXP, LONG2NUM(LDBL_MAX_10_EXP));
#endif
#ifdef FLT_DECIMAL_DIG
    DEFINE(FLT_DECIMAL_DIG, LONG2NUM(FLT_DECIMAL_DIG));
#endif
#ifdef DBL_DECIMAL_DIG
    DEFINE(DBL_DECIMAL_DIG, LONG2NUM(DBL_DECIMAL_DIG));
#endif
#ifdef LDBL_DECIMAL_DIG
    DEFINE(LDBL_DECIMAL_DIG, LONG2NUM(LDBL_DECIMAL_DIG));
#endif
#ifdef DECIMAL_DIG
    DEFINE(DECIMAL_DIG, LONG2NUM(DECIMAL_DIG));
#endif
#ifdef FLT_HAS_SUBNORM
    DEFINE(FLT_HAS_SUBNORM, LONG2NUM(FLT_HAS_SUBNORM));
#endif
#ifdef DBL_HAS_SUBNORM
    DEFINE(DBL_HAS_SUBNORM, LONG2NUM(DBL_HAS_SUBNORM));
#endif
#ifdef LDBL_HAS_SUBNORM
    DEFINE(LDBL_HAS_SUBNORM, LONG2NUM(LDBL_HAS_SUBNORM));
#endif

#ifdef FLT_MAX
    DEFINE(FLT_MAX, DBL2NUM(FLT_MAX));
#endif
#ifdef DBL_MAX
    DEFINE(DBL_MAX, DBL2NUM(DBL_MAX));
#endif
#ifdef FLT_EPSILON
    DEFINE(FLT_EPSILON, DBL2NUM(FLT_EPSILON));
#endif
#ifdef DBL_EPSILON
    DEFINE(DBL_EPSILON, DBL2NUM(DBL_EPSILON));
#endif
#ifdef FLT_MIN
    DEFINE(FLT_MIN, DBL2NUM(FLT_MIN));
#endif
#ifdef DBL_MIN
    DEFINE(DBL_MIN, DBL2NUM(DBL_MIN));
#endif
#ifdef FLT_TRUE_MIN
    DEFINE(FLT_TRUE_MIN, DBL2NUM(FLT_TRUE_MIN));
#endif
#ifdef DBL_TRUE_MIN
    DEFINE(DBL_TRUE_MIN, DBL2NUM(DBL_TRUE_MIN));
#endif

#undef DEFINE_MIN
#undef DEFINE_MAX
#undef DEFINE
#undef MIN2NUM
#undef MAX2NUM
    OBJ_FREEZE(h);
}
