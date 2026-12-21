#pragma once

// The random-number generator of the simulation loops in sim.cpp. It is an
// internal header: it is not installed and not part of the API. The tests
// include it to regenerate the draws of a replication and check the loops
// against brute-force versions of themselves.

#include <armadillo>
#include <cmath>
#include <cstdint>

namespace exubercore {
namespace detail {

inline std::uint64_t mix64(std::uint64_t z) {  // the SplitMix64 finaliser
  z = (z ^ (z >> 30)) * 0xBF58476D1CE4E5B9ULL;
  z = (z ^ (z >> 27)) * 0x94D049BB133111EBULL;
  return z ^ (z >> 31);
}

// xoshiro256** (Blackman & Vigna 2018), seeded by SplitMix64 from
// (seed, stream) so that each replication has a stream of its own.
class Rng {
 public:
  Rng(std::uint64_t seed, std::uint64_t stream) {
    std::uint64_t x = mix64(seed) ^ mix64(stream + 0x9E3779B97F4A7C15ULL);
    for (auto& w : s_) {
      x += 0x9E3779B97F4A7C15ULL;
      w = mix64(x);
    }
  }

  std::uint64_t next() {
    const std::uint64_t out = rotl(s_[1] * 5, 7) * 9;
    const std::uint64_t t = s_[1] << 17;
    s_[2] ^= s_[0];
    s_[3] ^= s_[1];
    s_[1] ^= s_[2];
    s_[0] ^= s_[3];
    s_[2] ^= t;
    s_[3] = rotl(s_[3], 45);
    return out;
  }

  double unif() { return static_cast<double>(next() >> 11) * 0x1.0p-53; }  // [0, 1)

  // An index in [0, k). The bias of the floor is below k / 2^53.
  arma::uword index(arma::uword k) { return static_cast<arma::uword>(unif() * k); }

  double normal() {  // Marsaglia's polar method, keeping the second draw
    if (has_spare_) {
      has_spare_ = false;
      return spare_;
    }
    double u, v, s;
    do {
      u = 2.0 * unif() - 1.0;
      v = 2.0 * unif() - 1.0;
      s = u * u + v * v;
    } while (s >= 1.0 || s == 0.0);
    const double m = std::sqrt(-2.0 * std::log(s) / s);
    spare_ = v * m;
    has_spare_ = true;
    return u * m;
  }

 private:
  static std::uint64_t rotl(std::uint64_t x, int k) { return (x << k) | (x >> (64 - k)); }
  std::uint64_t s_[4];
  double spare_ = 0.0;
  bool has_spare_ = false;
};

}  // namespace detail
}  // namespace exubercore
