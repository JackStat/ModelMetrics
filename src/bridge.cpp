#include <Rcpp.h>
#include <climits>
#include "core/counts.hpp"
#include "core/loss.hpp"
#include "core/residuals.hpp"
#include "label_error.h"

namespace {
// Read-only views borrow storage from the .Call arguments for this call only.
// Materialize ALTREP on the R thread and preserve integer/logical missingness.
class Input {
    const double* real = nullptr;
    const int* integer = nullptr;
public:
    explicit Input(SEXP x, R_xlen_t n) {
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
};
}

// [[Rcpp::export(rng = false)]]
Rcpp::List input_rows_(SEXP actual, SEXP predicted, SEXP weights, SEXP group,
                       int ng, std::string kind, bool na_rm, double cutoff = NA_REAL,
                       bool inclusive = false, bool lower = false, bool mask = false) {
    const R_xlen_t n = Rf_xlength(actual);
    const bool pooled = Rf_isNull(group), unit = Rf_isNull(weights);
    if (n > INT_MAX || ng < 0 || (pooled ? ng != 1 :
        (ng > n || TYPEOF(group) != INTSXP || Rf_xlength(group) != n)))
        Rcpp::stop("Invalid group dimensions");
    const bool binary = kind == "score" || kind == "probability";
    const bool probability = kind == "probability", labels = kind == "labels";
    const bool count = kind == "poisson", positive = kind == "nonnegative";
    if (!binary && !labels && !count && !positive && kind != "regression")
        Rcpp::stop("Unknown input scale");
    const bool decide = !R_IsNA(cutoff);
    if (decide && (!binary || !R_FINITE(cutoff) ||
                   (probability && (lower || cutoff < 0 || cutoff > 1))))
        Rcpp::stop("Invalid decision cutoff or scale");
    const Input y(actual, n), x(predicted, n), w(unit ? actual : weights, n);
    const int* id = pooled ? nullptr : INTEGER(group);
    // Fixed decisions and literal labels need no retained row index unless
    // a combined request also scores the rows.
    const bool need_mask = mask || (!decide && !labels);
    Rcpp::LogicalVector keep(need_mask ? n : 0);
    Rcpp::NumericMatrix cells(decide ? ng : 0, 4);
    Rcpp::NumericVector wrong(labels ? ng : 0);
    Rcpp::IntegerVector retained(ng);
    Rcpp::NumericVector total(ng), pos(ng), neg(ng);
    for (int i = 0; i < n; ++i) {
        if ((i & 65535) == 0) Rcpp::checkUserInterrupt();
        const int key = pooled ? 1 : id[i];
        if (key != NA_INTEGER && (key < 1 || key > ng)) Rcpp::stop("Invalid group index");
        const double a = y[i], b = x[i], mass = unit ? 1 : w[i];
        if (!ISNAN(a) && !R_FINITE(a)) Rcpp::stop("actual must be finite at row %d", i + 1);
        if (!ISNAN(b) && !R_FINITE(b)) Rcpp::stop("predicted must be finite at row %d", i + 1);
        if (!ISNAN(mass) && (!R_FINITE(mass) || mass < 0))
            Rcpp::stop("weights must be finite and nonnegative at row %d", i + 1);
        if (binary && !ISNAN(a) && a != 0 && a != 1)
            Rcpp::stop("Expected binary truth to be 0 or 1 or supply an explicit event at row %d", i + 1);
        if (probability && (b < 0 || b > 1))
            Rcpp::stop("Expected probability in [0,1] at row %d", i + 1);
        if ((count || positive) && (a < 0 || b < 0))
            Rcpp::stop("Expected nonnegative values at row %d", i + 1);
        if (count && !ISNAN(a) && a != std::floor(a))
            Rcpp::stop("Expected an integer count at row %d", i + 1);
        if (ISNAN(a) || ISNAN(b) || ISNAN(mass) || key == NA_INTEGER) {
            if (!na_rm) {
                const char* field = ISNAN(a) ? "actual" : ISNAN(b) ?
                    (binary ? "predicted score" : "predicted") : ISNAN(mass) ? "weights" : "group";
                if (labels && (ISNAN(a) || ISNAN(b)))
                    Rcpp::stop("missing labels in %s at row %d", field, i + 1);
                Rcpp::stop("Missing %s at row %d", field, i + 1);
            }
            continue;
        }
        if (need_mask) keep[i] = true;
        const int g = key - 1;
        ++retained[g];
        total[g] += mass;
        if (!R_FINITE(total[g])) Rcpp::stop("Group weight sum overflow");
        if (mass == 0) continue;
        if (labels) wrong[g] += modelmetrics::mismatch_mass(a, b, mass);
        if (decide) {
            const bool yes = modelmetrics::passes(b, cutoff, inclusive, lower);
            cells(g, modelmetrics::cell(a == 1, yes)) += mass;
        }
        if (binary) {
            if (a == 1) pos[g] += mass;
            else neg[g] += mass;
        }
    }
    return Rcpp::List::create(Rcpp::_["keep"] = keep, Rcpp::_["n_retained"] = retained,
                              Rcpp::_["weight_sum"] = total, Rcpp::_["positive"] = pos,
                              Rcpp::_["negative"] = neg, Rcpp::_["cells"] = cells,
                              Rcpp::_["wrong"] = wrong);
}

// The shared scan has already checked the domains and formed the joint mask.
// Evaluate R's log Poisson mass on the main thread. No clipped prediction or
// per-observation loss vector is needed.
// [[Rcpp::export(rng = false)]]
double log_loss_(SEXP actual, SEXP predicted, SEXP weights, Rcpp::LogicalVector keep,
                 double total, bool poisson) {
    const R_xlen_t n = Rf_xlength(actual);
    if (keep.size() != n || !R_FINITE(total) || total <= 0)
        Rcpp::stop("Invalid loss mask or total weight");
    const bool unit = Rf_isNull(weights);
    const Input y(actual, n), x(predicted, n), w(unit ? actual : weights, n);
    modelmetrics::MeanLoss mean(total);
    for (R_xlen_t i = 0; i < n; ++i) {
        if ((i & 65535) == 0) Rcpp::checkUserInterrupt();
        if (keep[i] != TRUE) continue;
        const double mass = unit ? 1.0 : w[i];
        if (mass == 0) continue;
        const double loss = poisson ? -R::dpois(y[i], x[i], true)
                                    : modelmetrics::binomial_loss(y[i] == 1, x[i]);
        // A positive count at zero rate has infinite loss at any positive
        // weight. Keep infinity out of the compensated sum.
        if (!R_FINITE(loss)) return loss;
        mean.add(loss, mass);
    }
    return mean.value();
}

// [[Rcpp::export(rng = false)]]
Rcpp::NumericVector residual_means_(SEXP actual, SEXP predicted, SEXP weights,
                                   Rcpp::LogicalVector keep, double total,
                                   bool absolute, bool squared, bool logarithmic) {
    const R_xlen_t n = Rf_xlength(actual);
    if (keep.size() != n || !R_FINITE(total) || total <= 0)
        Rcpp::stop("Invalid residual mask or total weight");
    const bool unit = Rf_isNull(weights);
    const Input y(actual, n), x(predicted, n), w(unit ? actual : weights, n);
    modelmetrics::ResidualSum abs_sum, square_sum, log_sum;
    for (R_xlen_t i = 0; i < n; ++i) {
        if ((i & 65535) == 0) Rcpp::checkUserInterrupt();
        if (keep[i] != TRUE) continue;
        const double mass = unit ? 1 : w[i];
        if (mass == 0) continue;
        const double a = y[i], b = x[i];
        if (absolute || squared) {
            double delta = std::abs(a - b);
            const int shift = R_FINITE(delta) ? 0 : 1;
            if (shift) delta = std::abs(a / 2 - b / 2);
            if (absolute) abs_sum.add(delta, mass, false, shift);
            if (squared) square_sum.add(delta, mass, true, shift);
        }
        if (logarithmic) {
            // log((1 + max) / (1 + min)), stable for adjacent large values.
            const double gap = std::abs(a - b) / (1 + std::min(a, b));
            log_sum.add(std::log1p(gap), mass, true);
        }
    }
    const double mse = square_sum.mean(total);
    return Rcpp::NumericVector::create(
        Rcpp::_["mae"] = abs_sum.mean(total), Rcpp::_["mse"] = mse,
        Rcpp::_["rmse"] = square_sum.mean(total, true), Rcpp::_["brier"] = mse,
        Rcpp::_["msle"] = log_sum.mean(total), Rcpp::_["rmsle"] = log_sum.mean(total, true));
}
