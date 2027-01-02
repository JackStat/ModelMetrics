#ifndef MODELMETRICS_RESIDUALS_HPP
#define MODELMETRICS_RESIDUALS_HPP

#include <cmath>

namespace modelmetrics {
// Sum weighted absolute or squared errors in power-of-two units. Keeping
// the exponent separate also lets us take roots before rounding the mean
// to double, e.g. RMSE(0, 1e200) when the corresponding MSE overflows.
class ResidualSum {
    int exponent = 0;
    double sum = 0, correction = 0;
public:
    void add(double magnitude, double weight, bool square, int shift = 0) {
        if (magnitude == 0) return;
        int e, w;
        double term = std::frexp(magnitude, &e);
        e += shift;
        if (square) {
            term *= term;
            e *= 2;
        }
        term *= std::frexp(weight, &w);
        e += w;
        if (sum == 0 || e > exponent) {
            sum = std::ldexp(sum, exponent - e);
            correction = std::ldexp(correction, exponent - e);
            exponent = e;
        }
        const double adjusted = std::ldexp(term, e - exponent) - correction;
        const double next = sum + adjusted;
        correction = (next - sum) - adjusted;
        sum = next;
    }

    double mean(double weight, bool root = false) const {
        int scale;
        double fraction = sum / std::frexp(weight, &scale);
        int power = exponent - scale;
        if (root) {
            if (power % 2 != 0) { fraction *= 2; --power; }
            fraction = std::sqrt(fraction);
            power /= 2;
        }
        return std::ldexp(fraction, power);
    }

    bool zero() const { return sum == 0; }
    double value() const { return std::ldexp(sum, exponent); }
    // Divide before rounding either sum to double.
    double over(const ResidualSum& other) const {
        return std::ldexp(sum / other.sum, exponent - other.exponent);
    }
};
}
#endif
