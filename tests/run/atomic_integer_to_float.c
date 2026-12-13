// run

//
// Converting an atomic integer to floating point used to hit
// 'invalid_default_case' in the IR cast emitter, because the switch handled
// IR_TYPE_atomic_bool but not the other atomic integer types.
//
// Cover every signed/unsigned width (8/16/32/64 bits) to both float and
// double. The values are chosen to be exactly representable and to make the
// signed/unsigned distinction visible: INT64_MIN vs 2^63, INT32_MIN vs 2^31,
// and so on.
//

#include <stdint.h>

static float atomic_s8_to_float(_Atomic int8_t x)     { return (float)x; }
static float atomic_u8_to_float(_Atomic uint8_t x)    { return (float)x; }
static float atomic_s16_to_float(_Atomic int16_t x)   { return (float)x; }
static float atomic_u16_to_float(_Atomic uint16_t x)  { return (float)x; }
static float atomic_s32_to_float(_Atomic int32_t x)   { return (float)x; }
static float atomic_u32_to_float(_Atomic uint32_t x)  { return (float)x; }
static float atomic_s64_to_float(_Atomic int64_t x)   { return (float)x; }
static float atomic_u64_to_float(_Atomic uint64_t x)  { return (float)x; }

static double atomic_s8_to_double(_Atomic int8_t x)   { return (double)x; }
static double atomic_u8_to_double(_Atomic uint8_t x)  { return (double)x; }
static double atomic_s16_to_double(_Atomic int16_t x) { return (double)x; }
static double atomic_u16_to_double(_Atomic uint16_t x){ return (double)x; }
static double atomic_s32_to_double(_Atomic int32_t x) { return (double)x; }
static double atomic_u32_to_double(_Atomic uint32_t x){ return (double)x; }
static double atomic_s64_to_double(_Atomic int64_t x) { return (double)x; }
static double atomic_u64_to_double(_Atomic uint64_t x){ return (double)x; }

int main(void)
{
    /* signed/unsigned 8-bit */
    if (atomic_s8_to_float(-128) != -128.0f) return 1;
    if (atomic_u8_to_float(255) != 255.0f) return 2;
    if (atomic_s8_to_double(-128) != -128.0) return 3;
    if (atomic_u8_to_double(255) != 255.0) return 4;

    /* signed/unsigned 16-bit */
    if (atomic_s16_to_float(-32768) != -32768.0f) return 5;
    if (atomic_u16_to_float(65535) != 65535.0f) return 6;
    if (atomic_s16_to_double(-32768) != -32768.0) return 7;
    if (atomic_u16_to_double(65535) != 65535.0) return 8;

    /* signed/unsigned 32-bit */
    if (atomic_s32_to_float(-2147483647 - 1) != -2147483648.0f) return 9;
    if (atomic_u32_to_float(2147483648u) != 2147483648.0f) return 10;
    if (atomic_s32_to_double(-2147483647 - 1) != -2147483648.0) return 11;
    if (atomic_u32_to_double(2147483648u) != 2147483648.0) return 12;

    /* signed/unsigned 64-bit */
    if (atomic_s64_to_float(-9223372036854775807LL - 1) != -9223372036854775808.0f) return 13;
    if (atomic_u64_to_float(9223372036854775808ULL) != 9223372036854775808.0f) return 14;
    if (atomic_s64_to_double(-9223372036854775807LL - 1) != -9223372036854775808.0) return 15;
    if (atomic_u64_to_double(9223372036854775808ULL) != 9223372036854775808.0) return 16;

    return 0;
}
