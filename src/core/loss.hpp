#ifndef MODELMETRICS_LOSS_HPP
#define MODELMETRICS_LOSS_HPP

#include <algorithm>
#include <cmath>
#include "residuals.hpp"

namespace modelmetrics {
// Validate the original probability first. Only the observed class needs
// a logarithm, and log1p preserves precision when p is very small.
inline double binomial_loss(bool event, double probability) {
    constexpr double eps = 1e-15;
    const double p = std::max(eps, std::min(probability, 1.0 - eps));
    return event ? -std::log(p) : -std::log1p(-p);
}

// The loss of a count is smallest if the mean equals the count. `least` is that
// value, and the rest is the cost of the difference. Needs one logarithm.
inline double poisson_loss(double count, double mean, double least) {
    return count == 0 ? mean : least + ((mean - count) - count * std::log(mean / count));
}

// A raw product of loss and weight can overflow, while dividing each term by
// the total first can erase a representable mean when individual
// contributions are subnormal. Keep the scaled sum for those.
class MeanLoss {
    const double total;
    double largest = 0;
    BlockSum sum;
public:
    explicit MeanLoss(double total_weight) : total(total_weight) {}

    void add(const double* loss, const double* weight, int n) {
        for (int i = 0; i < n; ++i) largest = std::max(largest, loss[i]);
        sum.add(loss, weight, n, false);
    }
    void add(double loss, double weight) { add(&loss, &weight, 1); }
    // Rounding the weight total can push a finite average above
    // the largest term, even to infinity at the top of the range.
    double value() const { return std::min(largest, sum.mean(total)); }
};
}
#endif
