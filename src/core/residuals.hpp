#ifndef MODELMETRICS_RESIDUALS_HPP
#define MODELMETRICS_RESIDUALS_HPP

#include <algorithm>
#include <cmath>
#include <limits>
#include "blocks.hpp"

namespace modelmetrics {
// Sum weighted absolute or squared errors in power-of-two units. Keeping
// the exponent separate also lets us take roots before rounding the mean
// to double, e.g. RMSE(0, 1e200) when the corresponding MSE overflows.
class ScaledSum {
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
    double over(const ScaledSum& other) const {
        return std::ldexp(sum / other.sum, exponent - other.exponent);
    }
};

// Most terms need no scaling. Add those directly and leave the rest to the
// scaled sum. Both take the same steps, so the result has the same bits if
// either one receives every term.
class ResidualSum {
    double sum = 0, excess = 0;
    ScaledSum scaled;
    ScaledSum all() const {
        ScaledSum result = scaled;
        result.add(sum, 1, false);
        return result;
    }
public:
    void add(double magnitude, double weight, bool square, int shift = 0) {
        if (shift || !ordinary(magnitude) || !ordinary(weight))
            return scaled.add(magnitude, weight, square, shift);
        const double term = (square ? magnitude * magnitude : magnitude) * weight;
        const double adjusted = term - excess, next = sum + adjusted;
        excess = (next - sum) - adjusted;
        sum = next;
    }
    double mean(double weight, bool root = false) const { return all().mean(weight, root); }
    bool zero() const { return sum == 0 && scaled.zero(); }
    double value() const { return all().value(); }
    double over(const ResidualSum& other) const { return all().over(other.all()); }
};

// One sum fed by blocks of terms from positive-weight rows.
class BlockSum {
    LaneSum direct;
    ScaledSum scaled;
public:
    // Any term or weight outside the ordinary range sends its whole block to
    // the scaled sum. NULL weights mean unit mass.
    void add(const double* term, const double* w, int n, bool square) {
        if (!all_ordinary(term, n) || (w && !all_ordinary(w, n))) {
            for (int i = 0; i < n; ++i) scaled.add(term[i], w ? w[i] : 1, square);
            return;
        }
        if (square && w) direct.add(n, [=](int i) { return term[i] * term[i] * w[i]; });
        else if (square) direct.add(n, [=](int i) { return term[i] * term[i]; });
        else if (w) direct.add(n, [=](int i) { return term[i] * w[i]; });
        else direct.add(n, [=](int i) { return term[i]; });
    }
    void add_scaled(double magnitude, double weight, bool square, int shift) {
        scaled.add(magnitude, weight, square, shift);
    }
    double mean(double weight, bool root = false) const {
        ScaledSum all = scaled;
        all.add(direct.value(), 1, false);
        return all.mean(weight, root);
    }
};

// The residual sums behind one request.
class Residuals {
    const bool use_absolute, use_square, use_logarithm;
public:
    BlockSum absolute, square, logarithm;
    Residuals(bool absolute, bool square, bool logarithm)
        : use_absolute(absolute), use_square(square), use_logarithm(logarithm) {}

    void add(const double* y, const double* x, const double* w, int n) {
        double gap[block_rows];
        int wide = 0;
        for (int i = 0; i < n; ++i) {
            gap[i] = std::abs(y[i] - x[i]);
            wide |= !(gap[i] <= std::numeric_limits<double>::max());
        }
        if (wide) {
            // Two finite values can lie further apart than any double.
            for (int i = 0; i < n; ++i) {
                const int shift = std::isfinite(gap[i]) ? 0 : 1;
                const double delta = shift ? std::abs(y[i] / 2 - x[i] / 2) : gap[i];
                if (use_absolute) absolute.add_scaled(delta, w ? w[i] : 1, false, shift);
                if (use_square) square.add_scaled(delta, w ? w[i] : 1, true, shift);
            }
        } else {
            if (use_absolute) absolute.add(gap, w, n, false);
            if (use_square) square.add(gap, w, n, true);
        }
        if (use_logarithm) {
            // log((1 + max) / (1 + min)), stable for adjacent large values.
            for (int i = 0; i < n; ++i) gap[i] /= 1 + std::min(y[i], x[i]);
            for (int i = 0; i < n; ++i) gap[i] = std::log1p(gap[i]);
            logarithm.add(gap, w, n, true);
        }
    }
};
}
#endif
