#ifndef MODELMETRICS_WEIGHTED_AUC_HPP
#define MODELMETRICS_WEIGHTED_AUC_HPP

#include <algorithm>
#include <cmath>
#include <vector>
#include "ordering.hpp"

namespace modelmetrics {
namespace weighted {

// Compensate both within ties and across scores. A large first case must
// not hide the combined contribution of many small cases.
class Sum {
    double total = 0, remainder = 0;
public:
    void add(double value) {
        const double next = total + value;
        remainder += total >= value ? (total - next) + value : (value - next) + total;
        total = next;
    }
    double value() const { return total + remainder; }
};

// Rescaling either class cancels in the pair ratio. Put its largest mass
// in [2^399, 2^400). With at most INT_MAX rows each class sum is below
// 2^431, leaving room for products while retaining small contributions.
inline int shift(double largest) {
    int exponent;
    std::frexp(largest, &exponent);
    return 400 - exponent;
}

// `read(i)` returns the i-th case in increasing score order.
template<class Read>
double scan(int n, Read read) {
    Sum lower_events, lower_others, wins, losses;
    for (int i = 0; i < n; ) {
        Case row = read(i);
        const double score = row.score;
        Sum events, others;
        do {
            if (row.event()) events.add(row.mass);
            else others.add(-row.mass);
            if (++i == n) break;
            row = read(i);
        } while (row.score == score);
        const double p = events.value(), q = others.value();
        // Split ties equally. Accumulating both directions keeps perfect
        // rankings at the endpoints and a single tied block exactly at 1/2.
        const double half = (p * q) / 2;
        wins.add(p * lower_others.value());
        wins.add(half);
        losses.add(q * lower_events.value());
        losses.add(half);
        lower_events.add(p);
        lower_others.add(q);
    }
    return wins.value() / (wins.value() + losses.value());
}

// Multiply by a power of two in two steps, since the whole factor can exceed
// the largest double.
class Scale {
    double first, second;
public:
    explicit Scale(int exponent)
        : first(std::ldexp(1, exponent / 2)), second(std::ldexp(1, exponent - exponent / 2)) {}
    double operator()(double x) const { return x * first * second; }
};

} // namespace weighted

// Finite binary inputs with positive mass in each class. The bridge checks
// lengths and determines the class maxima before any score comparisons.
inline double weighted_auc(const double* y, const double* x, const double* w, int n,
                           double max_event, double max_other) {
    const weighted::Scale event(weighted::shift(max_event)), other(weighted::shift(max_other));
    auto read = [&](int i) { return Case{x[i], y[i] == 1 ? event(w[i]) : -other(w[i])}; };
    bool up = true, down = true;
    for (int i = 1; i < n && (up || down); ++i) {
        up &= x[i - 1] <= x[i];
        down &= x[i - 1] >= x[i];
    }
    if (up || down) return weighted::scan(n, [&](int i) { return read(up ? i : n - 1 - i); });
    const std::vector<Case> cases = order_cases(n, read);
    return weighted::scan(static_cast<int>(cases.size()), [&](int i) { return cases[i]; });
}
} // namespace modelmetrics
#endif
