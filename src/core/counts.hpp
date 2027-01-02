#ifndef MODELMETRICS_COUNTS_HPP
#define MODELMETRICS_COUNTS_HPP

namespace modelmetrics {
// The ordered sweep orients lower scores before comparing. The streaming
// path can compare in either direction without allocating a negated vector.
inline bool passes(double score, double cutoff, bool inclusive, bool lower = false) {
    if (score == cutoff) return inclusive;
    return lower ? score < cutoff : score > cutoff;
}

// The order is shared with the columns emitted by the ordered sweep.
enum Cell { TP, FP, FN, TN };
inline Cell cell(bool event, bool predicted) {
    return predicted ? (event ? TP : FP) : (event ? FN : TN);
}
}
#endif
