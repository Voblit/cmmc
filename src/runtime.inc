// runtime linked into every compiled program
static const char *RUNTIME = R"RT(
#include <math.h>
#include <float.h>
#include <fenv.h>
#include <stdint.h>
#include <string.h>
__thread uint64_t cmm_args[64];
__thread uint32_t cmm_indicators;
enum { FOVER = 2, UNDER = 4, UNDEF = 8 };

/* floating point primitives of section 6.8; n is the float size in bytes */
uint64_t cmm_fprim(uint64_t bits, int64_t k, int n, int mode, int trap, int id)
{
    static const int modes[] = { FE_TONEAREST, FE_DOWNWARD, FE_UPWARD, FE_TOWARDZERO };
    int p = n == 8 ? DBL_MANT_DIG : FLT_MANT_DIG, e = 0;
    uint32_t raised = 0;
    double x, r = 0;
    float f;
    if (n == 8) memcpy(&x, &bits, 8);
    else { memcpy(&f, &bits, 4); x = f; }
    if (isfinite(x) && x != 0) frexp(x, &e);
    if (k > 5000) k = 5000;
    if (k < -5000) k = -5000;
    switch (id) {
    case 0: return (uint64_t)(int64_t)((x > 0) - (x < 0));
    case 1:
        if (x == 0 || !isfinite(x)) { if (trap) cmm_indicators |= UNDEF; return 0; }
        return (uint64_t)(int64_t)e;
    case 2: r = (x == 0 || !isfinite(x)) ? x : frexp(x, &e); break;
    case 3: {
        fesetround(modes[mode]);
        feclearexcept(FE_ALL_EXCEPT);
        if (n == 8) { volatile double v = scalbn(x, (int)k); r = v; }
        else { volatile float v = scalbnf((float)x, (int)k); r = v; }
        if (fetestexcept(FE_OVERFLOW)) raised = FOVER;
        if (fetestexcept(FE_UNDERFLOW)) raised = UNDER;
        fesetround(FE_TONEAREST);
        break;
    }
    case 4: case 5: {
        double max = n == 8 ? DBL_MAX : FLT_MAX, dir = id == 4 ? INFINITY : -INFINITY;
        if (x == (id == 4 ? max : -max)) raised = FOVER;
        r = n == 8 ? nextafter(x, dir) : nextafterf((float)x, (float)dir);
        break;
    }
    case 6:
        if (x == 0 || !isfinite(x)) { raised = UNDEF; r = 0; break; }
        r = ldexp(1.0, e - p);
        if (r < (n == 8 ? ldexp(1.0, -1074) : ldexp(1.0, -149))) { raised = UNDER; r = 0; }
        break;
    case 7: case 8:
        if (x == 0 || !isfinite(x) || k >= p) { r = x; break; }
        fesetround(modes[id == 7 ? 3 : mode]);
        { volatile double s = scalbn(x, (int)(k - e)); r = scalbn(nearbyint(s), (int)(e - k)); }
        fesetround(FE_TONEAREST);
        if (id == 8 && fabs(r) > (n == 8 ? DBL_MAX : FLT_MAX)) raised = FOVER;
        break;
    case 9: r = trunc(x); break;
    case 10: r = x - trunc(x); break;
    }
    if (trap) cmm_indicators |= raised;
    if (n == 8) memcpy(&bits, &r, 8);
    else { f = (float)r; bits = 0; memcpy(&bits, &f, 4); }
    return bits;
}
)RT";
