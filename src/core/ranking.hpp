#ifndef MODELMETRICS_RANKING_HPP
#define MODELMETRICS_RANKING_HPP

#include <cstdint>

namespace modelmetrics {

// Descending score order, preserving input order at ties. An event at zero-
// based position i contributes n - 1 - 2*i to the normalized gain numerator.
// Summing positions avoids a prefix array and a second, ideal ordering.
inline double ordered_gini(const double* y, int n) {
    std::int64_t events = 0, gain = 0;
    for (std::int64_t i = 0; i < n; ++i) {
        if (y[i] == 1) {
            ++events;
            gain += n - 1 - 2 * i;
        }
    }
    return static_cast<double>(gain) / (events * (n - events));
}

} // namespace modelmetrics
#endif
