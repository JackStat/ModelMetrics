#ifndef MODELMETRICS_AREAS_HPP
#define MODELMETRICS_AREAS_HPP

#include <algorithm>
#include <cmath>
#include <limits>
#include <stdexcept>
#include <vector>
#include "auc.hpp"
#include "weighted_auc.hpp"

namespace modelmetrics {
// Let the non-events take the part of the events. That ranks low scores first.
template<class Y>
struct Others {
    Y y;
    bool operator[](int i) const { return y[i] != 1; }
};

// One class against the rest.
struct Members {
    const int* code;
    int label;
    bool operator[](int i) const { return code[i] == label; }
};

// AUC of rows with positive mass in both classes. Equal positive weights
// cancel from every pair, so they take the unweighted route. NULL weights mean
// unit mass.
template<class Y, class X>
double pair_area(Y y, const X* x, const double* w, int n) {
    // A NaN would break the order that sorting relies on.
    bool finite = true;
    for (int i = 0; i < n; ++i) finite &= std::isfinite(static_cast<double>(x[i]));
    if (!finite) throw std::invalid_argument("Expected finite AUC scores");
    if (!w) return fast_auc(y, x, n).value;
    double smallest = std::numeric_limits<double>::infinity(), event = 0, other = 0;
    int kept = 0;
    for (int i = 0; i < n; ++i) if (w[i] > 0) {
        ++kept;
        smallest = std::min(smallest, w[i]);
        double& largest = y[i] == 1 ? event : other;
        largest = std::max(largest, w[i]);
    }
    if (smallest < std::max(event, other)) return weighted_auc(y, x, w, n, event, other);
    if (kept == n) return fast_auc(y, x, n).value;
    std::vector<unsigned char> truth;
    std::vector<X> score;
    truth.reserve(kept);
    score.reserve(kept);
    for (int i = 0; i < n; ++i) if (w[i] > 0) {
        truth.push_back(y[i] == 1);
        score.push_back(x[i]);
    }
    return fast_auc(truth.data(), score.data(), kept).value;
}
} // namespace modelmetrics
#endif
