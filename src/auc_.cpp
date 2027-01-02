#include <Rcpp.h>
#include <climits>
#include "core/auc.hpp"

namespace {
bool valid_score(double x) { return R_FINITE(x); }
bool valid_score(int x) { return x != NA_INTEGER; }

template<class Y, class X>
double checked_auc(const Y* y, const X* x, int n) {
    // Also protect the sort comparator and table indices on direct calls.
    for (int i = 0; i < n; ++i) {
        if (!valid_score(x[i])) Rcpp::stop("Expected finite AUC scores");
        if (y[i] != 0 && y[i] != 1) Rcpp::stop("Expected binary AUC outcomes");
    }
    return modelmetrics::fast_auc(y, x, n).value;
}

template<class Y>
double score_auc(const Y* y, SEXP x, int n) {
    switch (TYPEOF(x)) {
    case REALSXP: return checked_auc(y, REAL(x), n);
    case INTSXP: return checked_auc(y, INTEGER(x), n);
    case LGLSXP: return checked_auc(y, LOGICAL(x), n);
    default: Rcpp::stop("Expected numeric AUC scores");
    }
}
}

// [[Rcpp::export(rng = false)]]
double auc_(SEXP actual, SEXP predicted) {
    const R_xlen_t size = XLENGTH(actual);
    if (size != XLENGTH(predicted) || size > INT_MAX || size < 2)
        Rcpp::stop("Expected aligned AUC inputs of length 2 to INT_MAX");
    const int n = static_cast<int>(size);
    switch (TYPEOF(actual)) {
    case REALSXP: return score_auc(REAL(actual), predicted, n);
    case INTSXP: return score_auc(INTEGER(actual), predicted, n);
    case LGLSXP: return score_auc(LOGICAL(actual), predicted, n);
    default: Rcpp::stop("Expected binary AUC outcomes");
    }
}
