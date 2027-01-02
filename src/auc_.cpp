#include <Rcpp.h>
#include <climits>
#include "core/ranking.hpp"

// [[Rcpp::export(rng = false)]]
double auc_(Rcpp::NumericVector actual, Rcpp::NumericVector predicted) {
    const R_xlen_t n = actual.size();
    if (n != predicted.size() || n > INT_MAX)
        Rcpp::stop("Expected aligned AUC inputs");
    // Keep the sort comparator well-defined even for direct native calls.
    for (R_xlen_t i = 0; i < n; ++i)
        if (!R_FINITE(predicted[i])) Rcpp::stop("Expected finite AUC scores");
    return modelmetrics::binary_auc(actual.begin(), predicted.begin(), static_cast<int>(n));
}
