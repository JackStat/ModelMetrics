#ifndef MODELMETRICS_BLOCKS_HPP
#define MODELMETRICS_BLOCKS_HPP

#include "weighted_auc.hpp"

namespace modelmetrics {
// Kernels read rows in blocks that fit in the first-level cache. Plain loops
// over a block need no branches, so any compiler can vectorize them. The
// result depends only on these constants, never on the instruction set.
constexpr int block_rows = 512;
constexpr int lanes = 16;

// Weights and errors in this range can be squared, multiplied and added up
// over INT_MAX rows without overflow or underflow. Zero adds nothing.
constexpr double least = 0x1p-300, most = 0x1p300;
inline bool ordinary(double x) { return (x >= least) & (x <= most); }

inline bool all_ordinary(const double* x, int n) {
    int good = 0;
    for (int i = 0; i < n; ++i) good += ordinary(x[i]);
    if (good == n) return true;
    for (int i = 0; i < n; ++i) good += x[i] == 0;
    return good == n;
}

// Compensated sums side by side, over term(0) to term(n - 1). Call add() with
// full blocks, apart from the last, so that a row's lane follows from its
// position alone.
class LaneSum {
    double sum[lanes] = {}, excess[lanes] = {};
public:
    template<class Term> void add(int n, Term term) {
        int i = 0;
        for (; i + lanes <= n; i += lanes)
            for (int j = 0; j < lanes; ++j) step(j, term(i + j));
        for (int j = 0; i < n; ++i, ++j) step(j, term(i));
    }
    double value() const {
        weighted::Sum all;
        for (int j = 0; j < lanes; ++j) all.add(sum[j]);
        for (int j = 0; j < lanes; ++j) all.add(-excess[j]);
        return all.value();
    }
private:
    void step(int j, double x) {
        const double adjusted = x - excess[j];
        const double next = sum[j] + adjusted;
        excess[j] = (next - sum[j]) - adjusted;
        sum[j] = next;
    }
};
}
#endif
