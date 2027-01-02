#ifndef MODELMETRICS_WEIGHTED_AUC_HPP
#define MODELMETRICS_WEIGHTED_AUC_HPP

#include <algorithm>
#include <cmath>
#include <numeric>
#include <vector>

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

template<class Row>
double scan(const double* y, const double* x, const double* w, int n,
            int event_shift, int other_shift, Row row) {
    Sum lower_events, lower_others, wins, losses;
    for (int i = 0; i < n; ) {
        const double score = x[row(i)];
        Sum events, others;
        do {
            const int j = row(i++);
            if (y[j] == 1) events.add(std::ldexp(w[j], event_shift));
            else others.add(std::ldexp(w[j], other_shift));
        } while (i < n && x[row(i)] == score);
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

} // namespace weighted

// Finite binary inputs with positive mass in each class. The bridge checks
// lengths and determines the class maxima before any score comparisons.
inline double weighted_auc(const double* y, const double* x, const double* w, int n,
                           double max_event, double max_other) {
    const int a = weighted::shift(max_event), b = weighted::shift(max_other);
    bool up = true, down = true;
    for (int i = 1; i < n && (up || down); ++i) {
        up &= x[i - 1] <= x[i];
        down &= x[i - 1] >= x[i];
    }
    if (up || down)
        return weighted::scan(y, x, w, n, a, b, [=](int i) { return up ? i : n - 1 - i; });

    std::vector<int> index(n);
    std::iota(index.begin(), index.end(), 0);
    std::sort(index.begin(), index.end(), [x](int i, int j) { return x[i] < x[j]; });
    return weighted::scan(y, x, w, n, a, b, [&](int i) { return index[i]; });
}
} // namespace modelmetrics
#endif
