#ifndef MODELMETRICS_BLOCKS_HPP
#define MODELMETRICS_BLOCKS_HPP

#include <algorithm>
#include <cstdint>
#include "weighted_auc.hpp"

namespace modelmetrics {
// Kernels read rows in blocks that fit in the first-level cache. Plain loops
// over a block need no branches, so any compiler can vectorize them. The
// result depends only on these constants, never on the instruction set.
constexpr int block_rows = 512;
constexpr int lanes = 16;

// At R's default -O2, GCC vectorizes a loop only if its length is a constant.
// Full blocks therefore get a loop of their own.
template<class Step> inline void each_row(int n, Step step) {
    if (n == block_rows) for (int i = 0; i < block_rows; ++i) step(i);
    else for (int i = 0; i < n; ++i) step(i);
}

template<class Test> inline bool any_row(int n, Test test) {
    std::int64_t found = 0;
    if (n == block_rows) for (int i = 0; i < block_rows; ++i) found |= test(i);
    else for (int i = 0; i < n; ++i) found |= test(i);
    return found != 0;
}

template<class Test> inline int count_rows(int n, Test test) {
    int count = 0;
    if (n == block_rows) for (int i = 0; i < block_rows; ++i) count += test(i);
    else for (int i = 0; i < n; ++i) count += test(i);
    return count;
}

// Weights and errors in this range can be squared, multiplied and added up
// over INT_MAX rows without overflow or underflow. Zero adds nothing.
constexpr double least = 0x1p-300, most = 0x1p300;
inline bool ordinary(double x) { return (x >= least) & (x <= most); }

inline bool all_ordinary(const double* x, int n) {
    return !any_row(n, [=](int i) { return !ordinary(x[i]); }) ||
        !any_row(n, [=](int i) { return !(ordinary(x[i]) | (x[i] == 0)); });
}

// Compensated sums side by side, over term(0) to term(n - 1). Call add() with
// full blocks, apart from the last, so that a row's lane follows from its
// position alone.
class LaneSum {
    double sum[lanes] = {}, excess[lanes] = {};
public:
    template<class Term> void add(int n, Term term) {
        // Local copies cannot overlap the rows, which spares the compiler a
        // reload after every store.
        double s[lanes], e[lanes];
        std::copy(sum, sum + lanes, s);
        std::copy(excess, excess + lanes, e);
        int i = 0;
        for (; i + lanes <= n; i += lanes)
            for (int j = 0; j < lanes; ++j) step(s[j], e[j], term(i + j));
        for (int j = 0; i < n; ++i, ++j) step(s[j], e[j], term(i));
        std::copy(s, s + lanes, sum);
        std::copy(e, e + lanes, excess);
    }
    double value() const {
        weighted::Sum all;
        for (int j = 0; j < lanes; ++j) all.add(sum[j]);
        for (int j = 0; j < lanes; ++j) all.add(-excess[j]);
        return all.value();
    }
private:
    static void step(double& s, double& e, double x) {
        const double adjusted = x - e, next = s + adjusted;
        e = (next - s) - adjusted;
        s = next;
    }
};
}
#endif
