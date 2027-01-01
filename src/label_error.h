#ifndef MODELMETRICS_LABEL_ERROR_H
#define MODELMETRICS_LABEL_ERROR_H

#include <cstddef>

namespace modelmetrics {
inline double label_error(const double* truth, const double* decisions, std::size_t n) {
    std::size_t errors = 0;
    for (std::size_t i = 0; i < n; ++i) {
        if (truth[i] != decisions[i]) {
            ++errors;
        }
    }
    return static_cast<double>(errors) / n;
}
}

#endif
