// Time three hot kernels in three forms: one row at a time, the portable
// blocks used by the package, and hand-written SIMD for this processor.
// Every form must return the same bits. Usage: kernels [rows] [batches]
#include <algorithm>
#include <chrono>
#include <cstdio>
#include <cstdlib>
#include <random>
#include <vector>
#include "core/auc.hpp"
#include "core/residuals.hpp"
#include "core/scan.hpp"
#if defined(__aarch64__)
#include <arm_neon.h>
#elif defined(__x86_64__)
#include <immintrin.h>
#define AVX2 __attribute__((target("avx2")))
#endif
using namespace modelmetrics;

// Binary truth and a probability in every row.
static bool valid_rows(const double* y, const double* p, int n) {
    for (int i = 0; i < n; ++i) {
        if (!std::isfinite(y[i]) || !std::isfinite(p[i])) return false;
        if ((y[i] != 0 && y[i] != 1) || p[i] < 0 || p[i] > 1) return false;
    }
    return true;
}
static double squared_rows(const double* y, const double* p, int n) {
    ScaledSum sum;
    for (int i = 0; i < n; ++i) sum.add(std::abs(y[i] - p[i]), 1, true);
    return sum.mean(1);
}
static double squared_block(const double* y, const double* p, int n) {
    Residuals sums(false, true, false);
    for (int s = 0; s < n; s += block_rows) sums.add(y + s, p + s, nullptr, std::min(block_rows, n - s));
    return sums.square.mean(1);
}
static std::int64_t pairs_rows(const double* e, int a, const double* o, int b) {
    std::int64_t wins = 0;
    for (int i = 0; i < a; ++i) for (int j = 0; j < b; ++j)
        if (o[j] < e[i]) wins += 2; else if (o[j] == e[i]) ++wins;
    return wins;
}
static std::int64_t pairs_block(const double* e, int a, const double* o, int b) {
    std::int64_t wins = 0;
    for (int i = 0; i < a; ++i) {
        const double score = e[i];
        int count = 0;
        for (int j = 0; j < b; ++j) count += (o[j] < score) + (o[j] <= score);
        wins += count;
    }
    return wins;
}

#if defined(__aarch64__)
static const char* simd_name = "neon";
static bool simd_ready() { return true; }
static bool valid_simd(const double* y, const double* p, int n) {
    const float64x2_t zero = vdupq_n_f64(0), one = vdupq_n_f64(1);
    uint64x2_t good = vdupq_n_u64(~0ULL);
    int i = 0;
    for (; i + 2 <= n; i += 2) {
        const float64x2_t a = vld1q_f64(y + i), b = vld1q_f64(p + i);
        good = vandq_u64(good, vorrq_u64(vceqq_f64(a, zero), vceqq_f64(a, one)));
        good = vandq_u64(good, vandq_u64(vcgeq_f64(b, zero), vcleq_f64(b, one)));
    }
    return vgetq_lane_u64(good, 0) && vgetq_lane_u64(good, 1) && valid_rows(y + i, p + i, n - i);
}
static double squared_simd(const double* y, const double* p, int n) {
    float64x2_t sum[8], excess[8];
    for (int j = 0; j < 8; ++j) sum[j] = excess[j] = vdupq_n_f64(0);
    const float64x2_t low = vdupq_n_f64(least), high = vdupq_n_f64(most), zero = vdupq_n_f64(0);
    uint64x2_t good = vdupq_n_u64(~0ULL);
    for (int i = 0; i + lanes <= n; i += lanes) for (int j = 0; j < 8; ++j) {
        const float64x2_t d = vabdq_f64(vld1q_f64(y + i + 2 * j), vld1q_f64(p + i + 2 * j));
        good = vandq_u64(good, vorrq_u64(vceqq_f64(d, zero), vandq_u64(vcgeq_f64(d, low), vcleq_f64(d, high))));
        const float64x2_t x = vsubq_f64(vmulq_f64(d, d), excess[j]), next = vaddq_f64(sum[j], x);
        excess[j] = vsubq_f64(vsubq_f64(next, sum[j]), x);
        sum[j] = next;
    }
    if (!vgetq_lane_u64(good, 0) || !vgetq_lane_u64(good, 1)) return -1;
    double s[lanes], c[lanes];
    for (int j = 0; j < 8; ++j) { vst1q_f64(s + 2 * j, sum[j]); vst1q_f64(c + 2 * j, excess[j]); }
    weighted::Sum all;
    for (double value : s) all.add(value);
    for (double value : c) all.add(-value);
    return all.value();
}
static std::int64_t pairs_simd(const double* e, int a, const double* o, int b) {
    std::int64_t wins = 0;
    for (int i = 0; i < a; ++i) {
        const float64x2_t score = vdupq_n_f64(e[i]);
        uint64x2_t count[2] = {vdupq_n_u64(0), vdupq_n_u64(0)};
        int j = 0;
        for (; j + 4 <= b; j += 4) for (int k = 0; k < 2; ++k) {
            const float64x2_t x = vld1q_f64(o + j + 2 * k);
            count[k] = vsubq_u64(vsubq_u64(count[k], vcltq_f64(x, score)), vcleq_f64(x, score));
        }
        wins += vaddvq_u64(vaddq_u64(count[0], count[1]));
        for (; j < b; ++j) wins += (o[j] < e[i]) + (o[j] <= e[i]);
    }
    return wins;
}
#elif defined(__x86_64__)
static const char* simd_name = "avx2";
static bool simd_ready() { return __builtin_cpu_supports("avx2"); }
AVX2 static bool valid_simd(const double* y, const double* p, int n) {
    const __m256d zero = _mm256_setzero_pd(), one = _mm256_set1_pd(1);
    __m256d good = _mm256_cmp_pd(zero, zero, _CMP_EQ_OQ);
    int i = 0;
    for (; i + 4 <= n; i += 4) {
        const __m256d a = _mm256_loadu_pd(y + i), b = _mm256_loadu_pd(p + i);
        good = _mm256_and_pd(good, _mm256_or_pd(_mm256_cmp_pd(a, zero, _CMP_EQ_OQ), _mm256_cmp_pd(a, one, _CMP_EQ_OQ)));
        good = _mm256_and_pd(good, _mm256_and_pd(_mm256_cmp_pd(b, zero, _CMP_GE_OQ), _mm256_cmp_pd(b, one, _CMP_LE_OQ)));
    }
    return _mm256_movemask_pd(good) == 15 && valid_rows(y + i, p + i, n - i);
}
AVX2 static double squared_simd(const double* y, const double* p, int n) {
    __m256d sum[4], excess[4];
    for (int j = 0; j < 4; ++j) sum[j] = excess[j] = _mm256_setzero_pd();
    const __m256d low = _mm256_set1_pd(least), high = _mm256_set1_pd(most), zero = _mm256_setzero_pd();
    const __m256d sign = _mm256_set1_pd(-0.0);
    __m256d good = _mm256_cmp_pd(zero, zero, _CMP_EQ_OQ);
    for (int i = 0; i + lanes <= n; i += lanes) for (int j = 0; j < 4; ++j) {
        const __m256d d = _mm256_andnot_pd(sign, _mm256_sub_pd(_mm256_loadu_pd(y + i + 4 * j), _mm256_loadu_pd(p + i + 4 * j)));
        good = _mm256_and_pd(good, _mm256_or_pd(_mm256_cmp_pd(d, zero, _CMP_EQ_OQ),
            _mm256_and_pd(_mm256_cmp_pd(d, low, _CMP_GE_OQ), _mm256_cmp_pd(d, high, _CMP_LE_OQ))));
        const __m256d x = _mm256_sub_pd(_mm256_mul_pd(d, d), excess[j]), next = _mm256_add_pd(sum[j], x);
        excess[j] = _mm256_sub_pd(_mm256_sub_pd(next, sum[j]), x);
        sum[j] = next;
    }
    if (_mm256_movemask_pd(good) != 15) return -1;
    double s[lanes], c[lanes];
    for (int j = 0; j < 4; ++j) { _mm256_storeu_pd(s + 4 * j, sum[j]); _mm256_storeu_pd(c + 4 * j, excess[j]); }
    weighted::Sum all;
    for (double value : s) all.add(value);
    for (double value : c) all.add(-value);
    return all.value();
}
AVX2 static std::int64_t pairs_simd(const double* e, int a, const double* o, int b) {
    std::int64_t wins = 0;
    for (int i = 0; i < a; ++i) {
        const __m256d score = _mm256_set1_pd(e[i]);
        __m256i count = _mm256_setzero_si256();
        int j = 0;
        for (; j + 4 <= b; j += 4) {
            const __m256d x = _mm256_loadu_pd(o + j);
            count = _mm256_sub_epi64(count, _mm256_castpd_si256(_mm256_cmp_pd(x, score, _CMP_LT_OQ)));
            count = _mm256_sub_epi64(count, _mm256_castpd_si256(_mm256_cmp_pd(x, score, _CMP_LE_OQ)));
        }
        std::int64_t part[4];
        _mm256_storeu_si256(reinterpret_cast<__m256i*>(part), count);
        wins += part[0] + part[1] + part[2] + part[3];
        for (; j < b; ++j) wins += (o[j] < e[i]) + (o[j] <= e[i]);
    }
    return wins;
}
#else
static const char* simd_name = "none";
static bool simd_ready() { return false; }
static bool valid_simd(const double* y, const double* p, int n) { return valid_rows(y, p, n); }
static double squared_simd(const double* y, const double* p, int n) { return squared_block(y, p, n); }
static std::int64_t pairs_simd(const double* e, int a, const double* o, int b) { return pairs_block(e, a, o, b); }
#endif

template<class F>
static void batch(std::vector<double>& times, double& value, F f) {
    const auto start = std::chrono::steady_clock::now();
    value = f();
    times.push_back(std::chrono::duration<double, std::milli>(std::chrono::steady_clock::now() - start).count());
}

int main(int argc, char** argv) {
    // Whole sets of lanes, so that the SIMD sum needs no tail.
    const int n = (argc > 1 ? std::atoi(argv[1]) : 1000000) / lanes * lanes, batches = argc > 2 ? std::atoi(argv[2]) : 31;
    std::mt19937_64 random(9917);
    std::uniform_real_distribution<double> u;
    std::vector<double> y(n), p(n);
    for (int i = 0; i < n; ++i) { p[i] = u(random); y[i] = u(random) < .02 + .5 * p[i] * p[i]; }
    RowRule rule{};
    rule.binary = rule.probability = true;
    const int a = 8, b = 24, sets = n / (a + b);  // one AUC bucket of average size
    const bool simd = simd_ready();
    auto valid = [&](int form) {
        int good = 0;
        for (int s = 0; s < n; s += block_rows) {
            const int m = std::min(block_rows, n - s);
            good += form == 0 ? valid_rows(&y[s], &p[s], m) : form == 1 ?
                clean_block(&y[s], &p[s], nullptr, nullptr, 1, m, rule) : valid_simd(&y[s], &p[s], m);
        }
        return static_cast<double>(good);
    };
    auto squared = [&](int form) {
        return (form == 0 ? squared_rows : form == 1 ? squared_block : squared_simd)(y.data(), p.data(), n);
    };
    auto pairs = [&](int form) {
        std::int64_t wins = 0;
        for (int s = 0; s < sets; ++s) {
            const double *e = &p[s * (a + b)], *o = e + a;
            wins += form == 0 ? pairs_rows(e, a, o, b) : form == 1 ? pairs_block(e, a, o, b) : pairs_simd(e, a, o, b);
        }
        return static_cast<double>(wins);
    };
    std::printf("kernel\tform\trows\tmedian_ms\tiqr_ms\tequal\n");
    auto report = [&](const char* name, auto f) {
        std::vector<double> times[3];
        double value[3] = {};
        for (int r = 0; r < batches; ++r) for (int k = 0; k < 3; ++k) {
            const int form = r % 2 ? 2 - k : k;
            if (form < 2 || simd) batch(times[form], value[form], [&] { return f(form); });
        }
        const char* forms[] = {"rows", "blocks", simd_name};
        for (int form = 0; form < (simd ? 3 : 2); ++form) {
            std::vector<double>& t = times[form];
            std::sort(t.begin(), t.end());
            // The scaled sum adds in one chain, so it may round differently.
            const bool equal = form == 0 ? std::abs(value[0] / value[1] - 1) < 1e-14 : value[form] == value[1];
            std::printf("%s\t%s\t%d\t%.3f\t%.3f\t%s\n", name, forms[form], n, t[t.size() / 2],
                        t[t.size() * 3 / 4] - t[t.size() / 4], equal ? "yes" : "NO");
            if (!equal) std::exit(1);
        }
    };
    report("row check", valid);
    report("squared sum", squared);
    report("pair count", pairs);
}
