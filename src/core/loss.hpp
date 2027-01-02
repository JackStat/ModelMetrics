#ifndef MODELMETRICS_LOSS_HPP
#define MODELMETRICS_LOSS_HPP

#include <algorithm>
#include <cmath>

namespace modelmetrics {
// Validate the original probability first. Only the observed class needs
// a logarithm, and log1p preserves precision when p is very small.
inline double binomial_loss(bool event, double probability) {
    constexpr double eps = 1e-15;
    const double p = std::max(eps, std::min(probability, 1.0 - eps));
    return event ? -std::log(p) : -std::log1p(-p);
}

// Keep the weighted sum in units of the largest power of two seen so far.
// A raw product can overflow, while dividing each term by total first can
// erase a representable mean when individual contributions are subnormal.
class MeanLoss {
    const double total;
    int exponent = 0;
    double sum = 0.0;
    double correction = 0.0;
    double largest = 0.0;
public:
    explicit MeanLoss(double total_weight) : total(total_weight) {}

    void add(double loss, double weight) {
        if (loss == 0.0) return;
        largest = std::max(largest, loss);
        int power;
        double term = std::frexp(loss, &power);
        if (weight != 1.0) {
            int shift;
            term *= std::frexp(weight, &shift);
            power += shift;
        }
        if (sum == 0.0 || power > exponent) {
            sum = std::ldexp(sum, exponent - power);
            correction = std::ldexp(correction, exponent - power);
            exponent = power;
        }
        const double adjusted = std::ldexp(term, power - exponent) - correction;
        const double next = sum + adjusted;
        correction = (next - sum) - adjusted;
        sum = next;
    }
    double value() const {
        int shift;
        const double fraction = std::frexp(total, &shift);
        // Rounding the weight total can push a finite average above
        // the largest term, even to infinity at the top of the range.
        return std::min(largest, std::ldexp(sum / fraction, exponent - shift));
    }
};
}
#endif
