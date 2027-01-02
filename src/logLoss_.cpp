#include <Rcpp.h>
#include <climits>

// Visit the original columns in storage order. The only row-sized workspace
// is the running sum, its compensation and the observed probabilities.
// [[Rcpp::export(rng = false)]]
Rcpp::NumericVector observed_probabilities_(Rcpp::NumericVector column, SEXP predicted) {
    const bool frame = TYPEOF(predicted) == VECSXP && Rf_inherits(predicted, "data.frame");
    if (!frame && !Rf_isMatrix(predicted)) Rcpp::stop("Invalid class dimensions");
    if (column.size() > INT_MAX) Rcpp::stop("Invalid class dimensions");
    const int n = frame ? static_cast<int>(column.size()) : Rf_nrows(predicted);
    const int k = frame ? Rf_length(predicted) : Rf_ncols(predicted);
    if (k < 2 || column.size() != n) Rcpp::stop("Invalid class dimensions");
    Rcpp::NumericVector sum(n), error(n), selected(n);
    for (int i = 0; i < n; ++i) {
        const double j = column[i];
        if (!R_FINITE(j) || j < 1 || j > k || j != std::floor(j))
            Rcpp::stop("Invalid class index");
    }
    for (int j = 0; j < k; ++j) {
        SEXP x = frame ? VECTOR_ELT(predicted, j) : predicted;
        const R_xlen_t offset = frame ? 0 : static_cast<R_xlen_t>(j) * n;
        if ((TYPEOF(x) != REALSXP && TYPEOF(x) != INTSXP) ||
            XLENGTH(x) != (frame ? n : static_cast<R_xlen_t>(n) * k))
            Rcpp::stop("Expected aligned numeric columns");
        const double* real = TYPEOF(x) == REALSXP ? REAL(x) + offset : nullptr;
        const int* integer = real ? nullptr : INTEGER(x) + offset;
        for (int i = 0; i < n; ++i) {
            if ((i & 65535) == 0) Rcpp::checkUserInterrupt();
            const double p = real ? real[i] : (integer[i] == NA_INTEGER ? NA_REAL : integer[i]);
            if (ISNAN(p)) { sum[i] = NA_REAL; continue; }
            if (!R_FINITE(p)) Rcpp::stop("predicted must be finite");
            if (p < 0 || p > 1) Rcpp::stop("Expected each probability in [0,1]");
            if (column[i] == j + 1) selected[i] = p;
            const double adjusted = p - error[i];
            const double next = sum[i] + adjusted;
            error[i] = (next - sum[i]) - adjusted;
            sum[i] = next;
        }
    }
    for (int i = 0; i < n; ++i) {
        if (ISNAN(sum[i])) selected[i] = NA_REAL;
        // Single-precision models give rows that miss one by about 1e-7.
        else if (std::abs(sum[i] - 1) > 1e-6)
            Rcpp::stop("Each probability row must sum to one within 1e-6");
    }
    return selected;
}
