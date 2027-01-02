#ifndef MODELMETRICS_LABEL_ERROR_H
#define MODELMETRICS_LABEL_ERROR_H

namespace modelmetrics {
// Inputs are aligned and validated before this comparison. Labels need
// neither a positive class nor a numeric cutoff.
inline double mismatch_mass(double truth, double decision, double weight) {
    return truth == decision ? 0.0 : weight;
}
}
#endif
