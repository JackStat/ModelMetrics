#ifndef MODELMETRICS_VIEWS_H
#define MODELMETRICS_VIEWS_H

#include <Rcpp.h>
#include <algorithm>
#include "core/blocks.hpp"

namespace modelmetrics {
// Read-only views borrow storage from the .Call arguments for this call only.
// Materialize ALTREP on the R thread and preserve integer/logical missingness.
class Input {
    const double* real = nullptr;
    const int* integer = nullptr;
public:
    Input(SEXP x, R_xlen_t n) {
        if (Rf_xlength(x) != n || Rf_isObject(x) || !Rf_isNull(Rf_getAttrib(x, R_DimSymbol)))
            Rcpp::stop("Expected aligned plain vectors of the same length");
        open(x, 0);
    }
    // One column of a matrix with n rows. The caller has checked its shape.
    Input(SEXP matrix, R_xlen_t n, int column) { open(matrix, n * column); }
    double operator[](R_xlen_t i) const {
        if (real) return real[i];
        return integer[i] == NA_INTEGER ? NA_REAL : static_cast<double>(integer[i]);
    }
    // Call f with a typed pointer to row `start`.
    template<class F> auto at(R_xlen_t start, F f) const -> decltype(f(real)) {
        return real ? f(real + start) : f(integer + start);
    }
    // Rows [start, start + n). Double storage is read in place, and other
    // types are converted into the caller's buffer.
    const double* block(R_xlen_t start, int n, double* buffer) const {
        if (real) return real + start;
        const int* x = integer + start;
        for (int i = 0; i < n; ++i) buffer[i] = x[i] == NA_INTEGER ? NA_REAL : x[i];
        return buffer;
    }
private:
    void open(SEXP x, R_xlen_t start) {
        switch (TYPEOF(x)) {
        case REALSXP: real = REAL(x) + start; break;
        case INTSXP: integer = INTEGER(x) + start; break;
        case LGLSXP: integer = LOGICAL(x) + start; break;
        default: Rcpp::stop("Expected a numeric or logical vector");
        }
    }
};

// Visit the kept rows of positive weight among `n` rows from `first`, in order
// and in full blocks apart from the last. Blocks follow the surviving rows, so
// dropped rows cannot change the rounding of a sum. `f` gets NULL weights for
// unit mass. `poll` runs now and then, and may stop the loop with an exception.
template<class Poll, class F>
void each_block(const Input& y, const Input& x, const Input* w, const int* keep,
                R_xlen_t first, R_xlen_t n, Poll poll, F f) {
    double a[block_rows], b[block_rows], c[block_rows];
    double ys[block_rows], xs[block_rows], ws[block_rows];
    int held = 0;
    for (R_xlen_t done = 0; done < n; done += block_rows) {
        if ((done & 65535) == 0) poll();
        const R_xlen_t start = first + done;
        const int m = static_cast<int>(std::min<R_xlen_t>(block_rows, n - done));
        const double* yb = y.block(start, m, a);
        const double* xb = x.block(start, m, b);
        const double* wb = w ? w->block(start, m, c) : nullptr;
        int dropped = 0;
        if (keep) for (int i = 0; i < m; ++i) dropped |= keep[start + i] != TRUE;
        if (wb) for (int i = 0; i < m; ++i) dropped |= !(wb[i] > 0);
        if (!held && !dropped) {
            f(yb, xb, wb, m);
            continue;
        }
        for (int i = 0; i < m; ++i) {
            if ((keep && keep[start + i] != TRUE) || (wb && !(wb[i] > 0))) continue;
            ys[held] = yb[i];
            xs[held] = xb[i];
            if (wb) ws[held] = wb[i];
            if (++held == block_rows) {
                f(ys, xs, wb ? ws : nullptr, held);
                held = 0;
            }
        }
    }
    if (held) f(ys, xs, w ? ws : nullptr, held);
}
}
#endif
