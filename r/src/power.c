// power.c
// ::R8::
// 2026- EDG rtemis.org

// The power of the platform's library on Windows, `x^y` in the extended
// precision of powl(), rounded to a double, as R computes `^` there: pow() of
// MinGW-w64 11, which this library links, multiplies doubles repeatedly for a
// whole power and may miss the exact one by many units in the last place.
//
// R8's own threads call it, so it calls none of R's functions. powl() computes
// on the x87 unit, whose precision such a thread takes from R's main thread.

#ifdef _WIN32
#include <math.h>

double r8_power(double x, double y) {
    return (double) powl((long double) x, (long double) y);
}
#else
// C allows no empty file.
typedef int r8_power_of_the_platform;
#endif
