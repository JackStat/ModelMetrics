#ifndef MODELMETRICS_COUNTS_HPP
#define MODELMETRICS_COUNTS_HPP

#include <cstddef>
#include <vector>

namespace modelmetrics {
// The ordered sweep orients lower scores before comparing. The streaming
// path can compare in either direction without allocating a negated vector.
inline bool passes(double score, double cutoff, bool inclusive, bool lower = false) {
    if (score == cutoff) return inclusive;
    return lower ? score < cutoff : score > cutoff;
}

// The order is shared with the columns emitted by the ordered sweep.
enum Cell { TP, FP, FN, TN };
inline Cell cell(bool event, bool predicted) {
    return predicted ? (event ? TP : FP) : (event ? FN : TN);
}

// Cutoffs from the hardest to pass to the easiest, negated if lower scores
// pass. Halving without a branch keeps random scores as cheap as sorted ones.
class Ladder {
    std::vector<double> bars;
    const bool inclusive;
    const double sign;
    template<class Fails> int first(Fails fails) const {
        const double* base = bars.data();
        for (std::size_t size = bars.size(); size > 1; ) {
            const std::size_t half = size / 2;
            base += fails(base[half - 1]) * half;
            size -= half;
        }
        return static_cast<int>(base - bars.data()) + fails(*base);
    }
public:
    Ladder(const std::vector<double>& sorted, bool inclusive, bool lower)
        : bars(sorted), inclusive(inclusive), sign(lower ? -1 : 1) {
        for (double& bar : bars) bar *= sign;
    }
    // Position of the first cutoff that a score passes, or their number.
    int operator()(double score) const {
        const double x = sign * score;
        return inclusive ? first([x](double bar) { return x < bar; })
                         : first([x](double bar) { return x <= bar; });
    }
};
}
#endif
