#ifndef MODELMETRICS_RANKING_HPP
#define MODELMETRICS_RANKING_HPP

#include <algorithm>
#include <cstdint>
#include <numeric>
#include <vector>

namespace modelmetrics {

// Validated binary outcomes, finite scores and both classes present. The R
// bridge limits n to INT_MAX, so even twice the number of pairs fits in int64.
inline double binary_auc(const double* y, const double* x, int n) {
    std::vector<int> index(n);
    std::iota(index.begin(), index.end(), 0);
    std::sort(index.begin(), index.end(), [x](int a, int b) { return x[a] < x[b]; });

    std::int64_t negatives = 0, twice_wins = 0;
    for (int first = 0; first < n; ) {
        int end = first;
        std::int64_t events = 0;
        do {
            events += y[index[end]] == 1;
            ++end;
        } while (end < n && x[index[end]] == x[index[first]]);
        const std::int64_t tied = end - first - events;
        // Each event beats all earlier non-events and ties those in its block.
        twice_wins += events * (2 * negatives + tied);
        negatives += tied;
        first = end;
    }
    return static_cast<double>(twice_wins) / (2 * negatives * (n - negatives));
}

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
