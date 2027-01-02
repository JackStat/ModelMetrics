#include <Rcpp.h>
#include <climits>
#include <cmath>
#include <limits>
#include <vector>
#include "views.h"

using modelmetrics::any_row;
using modelmetrics::block_rows;
using modelmetrics::Input;

namespace {
// The columns of a matrix or data frame, read in place.
struct Columns {
    int rows = 0;
    std::vector<Input> column;
    explicit Columns(SEXP x) {
        const bool frame = TYPEOF(x) == VECSXP && Rf_inherits(x, "data.frame");
        if (!frame && !Rf_isMatrix(x)) Rcpp::stop("Invalid class dimensions");
        const int k = frame ? Rf_length(x) : Rf_ncols(x);
        const R_xlen_t n = !frame ? Rf_nrows(x) : k ? Rf_xlength(VECTOR_ELT(x, 0)) : 0;
        if (k < 2 || n > INT_MAX) Rcpp::stop("Invalid class dimensions");
        rows = static_cast<int>(n);
        for (int j = 0; j < k; ++j) column.push_back(frame ? Input(VECTOR_ELT(x, j), n) : Input(x, n, j));
    }
};

// Say what is wrong with the first invalid cell in column order, or else with
// the sums.
[[noreturn]] void explain(const Columns& x) {
    for (const Input& column : x.column) for (int i = 0; i < x.rows; ++i) {
        const double p = column[i];
        if (std::isinf(p)) Rcpp::stop("predicted must be finite");
        if (p < 0 || p > 1) Rcpp::stop("Expected each probability in [0,1]");
    }
    Rcpp::stop("Each probability row must sum to one within 1e-6");
}
}

// Check every probability and return the one of the observed class, or NA if
// any is missing from the row.
// [[Rcpp::export(rng = false)]]
Rcpp::NumericVector observed_probabilities_(SEXP column, SEXP predicted) {
    const Columns x(predicted);
    const int n = x.rows, k = static_cast<int>(x.column.size());
    if (Rf_xlength(column) != n) Rcpp::stop("Invalid class dimensions");
    if (TYPEOF(column) != INTSXP) Rcpp::stop("Invalid class index");
    const int* code = INTEGER(column);
    for (int i = 0; i < n; ++i) if (code[i] < 1 || code[i] > k) Rcpp::stop("Invalid class index");
    Rcpp::NumericVector selected(n);
    double* out = selected.begin();
    for (int start = 0; start < n; start += block_rows) {
        if ((start & 65535) == 0) Rcpp::checkUserInterrupt();
        const int m = std::min(block_rows, n - start);
        // A missing value carries through its row's sum and passes each check.
        double sum[block_rows] = {}, error[block_rows] = {}, buffer[block_rows];
        for (const Input& values : x.column) {
            const double* p = values.block(start, m, buffer);
            if (any_row(m, [=](int i) { return (p[i] < 0) | (p[i] > 1); })) explain(x);
            modelmetrics::each_row(m, [&](int i) {
                const double adjusted = p[i] - error[i], next = sum[i] + adjusted;
                error[i] = (next - sum[i]) - adjusted;
                sum[i] = next;
            });
        }
        // Single-precision models give rows that miss one by about 1e-7.
        if (any_row(m, [&](int i) { return std::abs(sum[i] - 1) > 1e-6; })) explain(x);
        for (int i = 0; i < m; ++i)
            out[start + i] = std::isnan(sum[i]) ? NA_REAL : x.column[code[start + i] - 1][start + i];
    }
    return selected;
}

// Zero for each row of finite scores and NA for a row with a missing one.
// [[Rcpp::export(rng = false)]]
Rcpp::IntegerVector complete_rows_(SEXP predicted) {
    const Columns x(predicted);
    Rcpp::IntegerVector state(x.rows);
    int* out = state.begin();
    for (int start = 0; start < x.rows; start += block_rows) {
        if ((start & 65535) == 0) Rcpp::checkUserInterrupt();
        const int m = std::min(block_rows, x.rows - start);
        double buffer[block_rows];
        for (const Input& values : x.column) {
            const double* p = values.block(start, m, buffer);
            if (!any_row(m, [=](int i) { return !(std::abs(p[i]) <= std::numeric_limits<double>::max()); })) continue;
            for (int i = 0; i < m; ++i) {
                if (std::isinf(p[i])) Rcpp::stop("predicted must be finite");
                if (std::isnan(p[i])) out[start + i] = NA_INTEGER;
            }
        }
    }
    return state;
}

// The first row of each group. Groups are numbered in order of first use.
// [[Rcpp::export(rng = false)]]
std::vector<int> first_rows_(Rcpp::IntegerVector id) {
    std::vector<int> first;
    for (R_xlen_t i = 0; i < id.size(); ++i)
        if (id[i] > static_cast<int>(first.size())) first.push_back(static_cast<int>(i) + 1);
    return first;
}

// Number whole-number keys in order of first use through a table of their
// range. NULL if the range is too wide for that.
// [[Rcpp::export(rng = false)]]
SEXP number_keys_(Rcpp::IntegerVector keys) {
    const R_xlen_t n = keys.size();
    const int* key = keys.begin();
    int low = INT_MAX, high = INT_MIN;
    for (R_xlen_t i = 0; i < n; ++i) if (key[i] != NA_INTEGER) {
        low = std::min(low, key[i]);
        high = std::max(high, key[i]);
    }
    if (low > high || static_cast<double>(high) - low > 2. * n + 1000) return R_NilValue;
    std::vector<int> number(static_cast<std::size_t>(static_cast<long long>(high) - low + 1));
    Rcpp::IntegerVector code(n);
    int used = 0;
    for (R_xlen_t i = 0; i < n; ++i) {
        if (key[i] == NA_INTEGER) {
            code[i] = NA_INTEGER;
            continue;
        }
        int& own = number[static_cast<std::size_t>(static_cast<long long>(key[i]) - low)];
        if (!own) own = ++used;
        code[i] = own;
    }
    return code;
}
