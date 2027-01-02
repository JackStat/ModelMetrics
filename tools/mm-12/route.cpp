#include <Rcpp.h>
#include <climits>
#include "core/auc.hpp"

// Untimed diagnostic on the benchmark's validated numeric labels and scores.
// [[Rcpp::export]]
std::string selected_route(Rcpp::NumericVector y, Rcpp::NumericVector x) {
    if (y.size() != x.size() || y.size() > INT_MAX || y.size() < 2)
        Rcpp::stop("Unsupported benchmark length");
    const auto result = modelmetrics::fast_auc(y.begin(), x.begin(), static_cast<int>(y.size()));
    using modelmetrics::AucRoute;
    switch (result.route) {
    case AucRoute::ordered: return "ordered";
    case AucRoute::bounded: return "bounded";
    case AucRoute::grid: return "grid";
    case AucRoute::sparse: return "sparse";
    case AucRoute::partition: return "partition";
    default: return "fallback";
    }
}
