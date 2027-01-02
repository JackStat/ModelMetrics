#ifndef MODELMETRICS_CURVES_HPP
#define MODELMETRICS_CURVES_HPP

#include <algorithm>
#include <cmath>
#include <stdexcept>
#include "weighted_auc.hpp"

namespace modelmetrics {

struct CurveSummary {
    double auc, pauc, average_precision, pr_auc_trapezoid, ks_signed;
    int ks_index;
};

// Clip each ROC segment separately. Vertical jumps have no area, but the
// following segment starts at the top of the jump, even at an interval edge.
inline double clipped_area(double x0, double y0, double x1, double y1,
                           double left, double right) {
    const double a = std::max(left, x0), b = std::min(right, x1);
    if (b <= a) return 0;
    const double ya = y0 + (y1 - y0) * ((a - x0) / (x1 - x0));
    const double yb = y0 + (y1 - y0) * ((b - x0) / (x1 - x0));
    return (b - a) * ((ya + yb) / 2);
}

// The caller supplies complete blocks in sweep order. Emit the origin once,
// then one point per block. No interpolation points enter the observed curve.
template<class Emit>
CurveSummary ranking_curves(const double* negative, const double* positive, int n,
                            double left, double right, Emit emit) {
    if (!(0 <= left && left < right && right <= 1))
        throw std::invalid_argument("Invalid FPR interval");
    weighted::Sum negatives, positives;
    for (int i = 0; i < n; ++i) {
        const double q = negative[i], p = positive[i];
        if (!std::isfinite(q) || !std::isfinite(p) || q < 0 || p < 0 || (q == 0 && p == 0))
            throw std::invalid_argument("Invalid curve block mass");
        negatives.add(q);
        positives.add(p);
    }
    const double neg = negatives.value(), pos = positives.value();
    if (!(neg > 0 && pos > 0 && std::isfinite(neg) && std::isfinite(pos)))
        throw std::invalid_argument("Curves require two finite positive class totals");

    // Compare gaps with a common denominator. This keeps equal gaps such as
    // 1/3 - 0 and 1 - 2/3 tied. Power-of-two scaling protects the products.
    const weighted::Scale negative_unit(weighted::shift(neg)), positive_unit(weighted::shift(pos));
    const double q = negative_unit(neg), p = positive_unit(pos);
    double best = 0, signed_gap = 0, fpr = 0, tpr = 0, precision = 1;
    int at = 0;
    weighted::Sum fp, tp, area, partial, ap, trapezoid;
    emit(0, 0., 0., fpr, tpr, precision);
    for (int i = 0; i < n; ++i) {
        fp.add(negative[i]);
        tp.add(positive[i]);
        const double x = fp.value() / neg, y = tp.value() / pos;
        const double total = tp.value() + fp.value();
        const double pr = std::isfinite(total) ? tp.value() / total :
            (tp.value() / 2) / (tp.value() / 2 + fp.value() / 2);
        // Compensate the rounded second product. A fused multiply-subtract
        // alone can leave a residual even when both products are identical.
        const double a = positive_unit(tp.value()), b = negative_unit(fp.value());
        const double bp = b * p;
        const double gap = std::fma(a, q, -bp) - std::fma(b, p, -bp);
        if (x != y && std::abs(gap) > best) {
            best = std::abs(gap);
            signed_gap = y - x;
            at = i + 1;
        }
        const double dx = negative[i] / neg, dy = positive[i] / pos;
        const double segment = dx * ((tpr + y) / 2);
        area.add(segment);
        partial.add(left <= fpr && x <= right ? segment :
                    clipped_area(fpr, tpr, x, y, left, right));
        ap.add(dy * pr);
        trapezoid.add(dy * ((precision + pr) / 2));
        emit(i + 1, tp.value(), fp.value(), x, y, pr);
        fpr = x;
        tpr = y;
        precision = pr;
    }
    return {area.value(), partial.value(), ap.value(), trapezoid.value(), signed_gap, at};
}

} // namespace modelmetrics
#endif
