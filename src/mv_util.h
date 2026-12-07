// Small portable helpers shared by the engine and the kNN code.
//  * popcount64: no target attributes and no function multiversioning (those
//    need ifunc support and misbehave under sanitizers and LTO). With
//    -mpopcnt / -march=native the compiler emits the hardware instruction; the
//    default build uses the compiler's own portable sequence.
//  * Sum: Neumaier compensated summation of doubles, deterministic on every
//    IEEE-754 platform (no long double, whose width differs between platforms).
#ifndef THEORY_MV_UTIL_H
#define THEORY_MV_UTIL_H
#include <cmath>
#include <cstdint>

namespace mvq {

inline int popcount64(uint64_t x) {
#if defined(__GNUC__) || defined(__clang__)
  return __builtin_popcountll(x);   // hardware instruction when the target has one, libgcc routine otherwise
#else
  x = x - ((x >> 1) & 0x5555555555555555ULL);
  x = (x & 0x3333333333333333ULL) + ((x >> 2) & 0x3333333333333333ULL);
  x = (x + (x >> 4)) & 0x0F0F0F0F0F0F0F0FULL;
  return static_cast<int>((x * 0x0101010101010101ULL) >> 56);
#endif
}

struct Sum {
  double s = 0, c = 0;
  void add(double x) {
    const double t = s + x;
    if (std::fabs(s) >= std::fabs(x)) c += (s - t) + x;
    else c += (x - t) + s;
    s = t;
  }
  double value() const { return s + c; }
};

}  // namespace mvq
#endif
