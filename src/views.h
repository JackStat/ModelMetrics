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
        switch (TYPEOF(x)) {
        case REALSXP: real = REAL(x); break;
        case INTSXP: integer = INTEGER(x); break;
        case LGLSXP: integer = LOGICAL(x); break;
        default: Rcpp::stop("Expected a numeric or logical vector");
        }
    }
    double operator[](R_xlen_t i) const {
        if (real) return real[i];
        return integer[i] == NA_INTEGER ? NA_REAL : static_cast<double>(integer[i]);
    }
    // Rows [start, start + n). Double storage is read in place, and other
    // types are converted into the caller's buffer.
    const double* block(R_xlen_t start, int n, double* buffer) const {
        if (real) return real + start;
        const int* x = integer + start;
        for (int i = 0; i < n; ++i) buffer[i] = x[i] == NA_INTEGER ? NA_REAL : x[i];
        return buffer;
    }
};

// Visit the kept rows of positive weight in order, in full blocks apart from
// the last. Blocks follow the surviving rows, so dropped rows cannot change
// the rounding of a sum. `f` gets NULL weights for unit mass.
template<class F>
void each_block(const Input& y, const Input& x, const Input* w, const int* keep,
                R_xlen_t n, F f) {
    double a[block_rows], b[block_rows], c[block_rows];
    double ys[block_rows], xs[block_rows], ws[block_rows];
    int held = 0;
    for (R_xlen_t start = 0; start < n; start += block_rows) {
        if ((start & 65535) == 0) Rcpp::checkUserInterrupt();
        const int m = static_cast<int>(std::min<R_xlen_t>(block_rows, n - start));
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
