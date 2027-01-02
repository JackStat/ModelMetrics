#ifndef MODELMETRICS_GAINS_HPP
#define MODELMETRICS_GAINS_HPP

#include <cmath>
#include <limits>
#include <stdexcept>
#include "weighted_auc.hpp"

namespace modelmetrics {
namespace gains {

struct Mass {
    weighted::Sum population, events;
    void add(double negative, double positive) {
        population.add(negative);
        population.add(positive);
        events.add(positive);
    }
};

struct Measures {
    double weight, event_weight, depth, capture, event_rate, lift;
};

// Compute (events / weight) / (all_events / total) without multiplying
// raw masses or losing a representable lift when a rate underflows.
inline double lift(double events, double weight, double all_events, double total) {
    if (events == 0) return 0;
    int a, b, c, d;
    const double numerator = std::frexp(events, &a) * std::frexp(total, &b);
    const double denominator = std::frexp(weight, &c) * std::frexp(all_events, &d);
    return std::ldexp(numerator / denominator, a + b - c - d);
}

inline Measures measure(const Mass& mass, double total, double all_events) {
    const double w = mass.population.value(), e = mass.events.value();
    const double missing = std::numeric_limits<double>::quiet_NaN();
    return {w, e, w / total, e / all_events, w ? e / w : missing,
            w ? lift(e, w, all_events, total) : missing};
}

// Inputs are complete, nonempty score blocks, most event-like first.
// Accumulate each band directly: differencing rounded cumulative masses
// can erase a small last band. Empty bands still retain their target row.
template<class Point, class Decile>
void sweep(const double* negative, const double* positive, int n,
           Point point, Decile decile) {
    Mass all;
    bool has_negative = false;
    for (int i = 0; i < n; ++i) {
        const double q = negative[i], p = positive[i];
        if (!std::isfinite(q) || !std::isfinite(p) || q < 0 || p < 0 || (p == 0 && q == 0))
            throw std::invalid_argument("Invalid gains block mass");
        all.add(q, p);
        has_negative |= q > 0;
    }
    const double total = all.population.value(), events = all.events.value();
    if (!has_negative || !(events > 0) || !std::isfinite(total))
        throw std::invalid_argument("Gains require both classes and finite total weight");

    Mass selected, band;
    int target = 1;
    for (int i = 0; i < n; ++i) {
        selected.add(negative[i], positive[i]);
        band.add(negative[i], positive[i]);
        const Measures row = measure(selected, total, events);
        point(i, row);
        // Allow a few ulps for common rescaling at decimal boundaries.
        // Always consume every row at 100%, even if depth rounded to 1 early.
        while (target <= 10) {
            const double depth = target / 10.;
            const double tolerance = 4 * std::numeric_limits<double>::epsilon() * depth;
            if (i + 1 < n && (target == 10 || row.depth + tolerance < depth)) break;
            decile(target - 1, i, measure(band, total, events));
            band = Mass();
            ++target;
        }
    }
}

} // namespace gains
} // namespace modelmetrics
#endif
