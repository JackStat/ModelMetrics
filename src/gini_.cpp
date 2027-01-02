#include <Rcpp.h>
#include <climits>
#include "core/ranking.hpp"

// [[Rcpp::export(rng = false)]]
double gini_(Rcpp::NumericVector actual) {
    if (actual.size() > INT_MAX) Rcpp::stop("Too many Gini observations");
    return modelmetrics::ordered_gini(actual.begin(), static_cast<int>(actual.size()));
}
