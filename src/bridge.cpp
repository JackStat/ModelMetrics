#include <Rcpp.h>
#include <climits>
#include <vector>
#include "core/calibration.hpp"
#include "core/counts.hpp"
#include "core/loss.hpp"
#include "core/residuals.hpp"
#include "core/scan.hpp"
#include "views.h"

using modelmetrics::Input;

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
    // Fixed decisions and literal labels need no row mask unless a combined
    // request also scores the rows. NULL means that every row was kept.
    const bool need_mask = mask || (!decide && !labels);
    Rcpp::RObject keep;
    int* kept = nullptr;

    using modelmetrics::block_rows;
    const modelmetrics::RowRule rule = {binary, probability, count, positive, labels,
                                        decide, cutoff, inclusive, lower};
    std::vector<modelmetrics::Tally> groups(ng);
    double a_block[block_rows], b_block[block_rows], w_block[block_rows];
    int yes[block_rows] = {};
    for (R_xlen_t start = 0; start < n; start += block_rows) {
        if ((start & 65535) == 0) Rcpp::checkUserInterrupt();
        const int m = static_cast<int>(std::min<R_xlen_t>(block_rows, n - start));
        const double* ys = y.block(start, m, a_block);
        const double* xs = x.block(start, m, b_block);
        const double* ws = unit ? nullptr : w.block(start, m, w_block);
        const int* ids = pooled ? nullptr : id + start;
        if (modelmetrics::clean_block(ys, xs, ws, ids, ng, m, rule)) {
            if (decide) modelmetrics::decisions(xs, m, rule, yes);
            if (pooled) {
                groups[0].add(ys, xs, ws, m, yes, rule);
                if (!R_FINITE(groups[0].total)) Rcpp::stop("Group weight sum overflow");
            } else for (int i = 0; i < m; ++i) {
                modelmetrics::Tally& group = groups[ids[i] - 1];
                group.add(ys[i], xs[i], ws ? ws[i] : 1, yes[i], rule);
                if (!R_FINITE(group.total)) Rcpp::stop("Group weight sum overflow");
            }
            if (kept) std::fill(kept + start, kept + start + m, TRUE);
            continue;
        }
        // Some row is missing, invalid or ungrouped. Name the first problem,
        // or leave the row out.
        for (int j = 0; j < m; ++j) {
            const int i = static_cast<int>(start) + j, key = pooled ? 1 : ids[j];
            if (key != NA_INTEGER && (key < 1 || key > ng)) Rcpp::stop("Invalid group index");
            const double a = ys[j], b = xs[j], mass = unit ? 1 : ws[j];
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
                if (need_mask && !kept) {
                    keep = Rcpp::LogicalVector(n, FALSE);
                    kept = LOGICAL(keep);
                    std::fill(kept, kept + i, TRUE);
                }
                continue;
            }
            if (kept) kept[i] = TRUE;
            const bool passed = decide && modelmetrics::passes(b, cutoff, inclusive, lower);
            groups[key - 1].add(a, b, mass, passed, rule);
            if (!R_FINITE(groups[key - 1].total)) Rcpp::stop("Group weight sum overflow");
        }
    }

    Rcpp::NumericMatrix cells(decide ? ng : 0, 4);
    Rcpp::NumericVector wrong(labels ? ng : 0);
    Rcpp::IntegerVector retained(ng);
    Rcpp::NumericVector total(ng), pos(ng), neg(ng);
    for (int g = 0; g < ng; ++g) {
        const modelmetrics::Tally& group = groups[g];
        retained[g] = group.rows;
        total[g] = group.total;
        pos[g] = group.positive;
        neg[g] = group.negative;
        if (labels) wrong[g] = group.wrong;
        for (int j = 0; decide && j < 4; ++j) cells(g, j) = group.cells[j];
    }
    return Rcpp::List::create(Rcpp::_["keep"] = keep, Rcpp::_["n_retained"] = retained,
                              Rcpp::_["weight_sum"] = total, Rcpp::_["positive"] = pos,
                              Rcpp::_["negative"] = neg, Rcpp::_["cells"] = cells,
                              Rcpp::_["wrong"] = wrong);
}

// NULL means every row. Otherwise the mask from the scan, one flag per row.
static const int* row_mask(SEXP keep, R_xlen_t n, double total, const char* label) {
    if ((!Rf_isNull(keep) && (TYPEOF(keep) != LGLSXP || Rf_xlength(keep) != n)) ||
        !R_FINITE(total) || total <= 0)
        Rcpp::stop("Invalid %s mask or total weight", label);
    return Rf_isNull(keep) ? nullptr : LOGICAL(keep);
}

// The shared scan has already checked the domains and formed the joint mask.
// Evaluate R's log Poisson mass on the main thread. No clipped prediction or
// per-observation loss vector is needed.
// [[Rcpp::export(rng = false)]]
double log_loss_(SEXP actual, SEXP predicted, SEXP weights, SEXP keep,
                 double total, bool poisson) {
    const R_xlen_t n = Rf_xlength(actual);
    const int* kept = row_mask(keep, n, total, "loss");
    const bool unit = Rf_isNull(weights);
    const Input y(actual, n), x(predicted, n), w(unit ? actual : weights, n);
    modelmetrics::MeanLoss mean(total);
    double infinite = 0;
    modelmetrics::each_block(y, x, unit ? nullptr : &w, kept, n,
        [&](const double* a, const double* b, const double* mass, int m) {
            double loss[modelmetrics::block_rows];
            if (poisson) for (int i = 0; i < m; ++i) loss[i] = -R::dpois(a[i], b[i], true);
            else for (int i = 0; i < m; ++i) loss[i] = modelmetrics::binomial_loss(a[i] == 1, b[i]);
            // A positive count at zero rate has infinite loss at any positive
            // weight. Keep infinity out of the compensated sum.
            for (int i = 0; poisson && i < m; ++i) if (!R_FINITE(loss[i])) {
                infinite = loss[i];
                return;
            }
            mean.add(loss, mass, m);
        });
    return infinite == 0 ? mean.value() : infinite;
}

// [[Rcpp::export(rng = false)]]
Rcpp::NumericVector residual_means_(SEXP actual, SEXP predicted, SEXP weights, SEXP keep,
                                   double total, bool absolute, bool squared, bool logarithmic) {
    const R_xlen_t n = Rf_xlength(actual);
    const int* kept = row_mask(keep, n, total, "residual");
    const bool unit = Rf_isNull(weights);
    const Input y(actual, n), x(predicted, n), w(unit ? actual : weights, n);
    modelmetrics::Residuals sums(absolute, squared, logarithmic);
    modelmetrics::each_block(y, x, unit ? nullptr : &w, kept, n,
        [&](const double* a, const double* b, const double* mass, int m) {
            sums.add(a, b, mass, m);
        });
    const double mse = sums.square.mean(total);
    return Rcpp::NumericVector::create(
        Rcpp::_["mae"] = sums.absolute.mean(total), Rcpp::_["mse"] = mse,
        Rcpp::_["rmse"] = sums.square.mean(total, true), Rcpp::_["brier"] = mse,
        Rcpp::_["msle"] = sums.logarithm.mean(total),
        Rcpp::_["rmsle"] = sums.logarithm.mean(total, true));
}

// Each index list selects one group's retained rows, and NULL selects every
// row. The shared scan has already checked the domains. Keep the bin table
// only on request.
// [[Rcpp::export(rng = false)]]
Rcpp::List calibration_bins_(SEXP actual, SEXP predicted, SEXP weights, Rcpp::List groups,
                             Rcpp::NumericVector edges, bool keep_bins) {
    const R_xlen_t n = Rf_xlength(actual), k = edges.size() - 1;
    if (k < 1 || k > INT_MAX || groups.size() > INT_MAX / (keep_bins ? k : 1) ||
        edges[0] != 0 || edges[k] != 1)
        Rcpp::stop("Invalid calibration dimensions");
    const bool unit = Rf_isNull(weights);
    const Input y(actual, n), x(predicted, n), w(unit ? actual : weights, n);
    const int ng = groups.size();
    Rcpp::NumericMatrix bins(keep_bins ? ng * k : 0, 6);
    Rcpp::NumericVector ece(ng, NA_REAL), oe(ng, NA_REAL);
    for (int g = 0; g < ng; ++g) {
        const bool every = Rf_isNull(groups[g]);
        Rcpp::IntegerVector rows;
        if (!every) rows = groups[g];
        modelmetrics::Calibration table(edges.begin(), k);
        for (R_xlen_t i = 0, size = every ? n : rows.size(); i < size; ++i) {
            if ((i & 65535) == 0) Rcpp::checkUserInterrupt();
            if (!every && (rows[i] == NA_INTEGER || rows[i] < 1 || rows[i] > n))
                Rcpp::stop("Invalid group index");
            const R_xlen_t j = every ? i : rows[i] - 1;
            if (unit) table.count(y[j] == 1, x[j]);
            else if (w[j] > 0) table.add(y[j] == 1, x[j], w[j]);
        }
        if (unit) table.settle();
        const bool scored = table.total().rows > 0;
        if (scored) {
            ece[g] = table.ece();
            const double ratio = table.oe();
            if (!ISNAN(ratio)) oe[g] = ratio;
        }
        for (int b = 0; keep_bins && b < k; ++b) {
            const modelmetrics::CalibrationBin& bin = table[b];
            const R_xlen_t row = g * k + b;
            bins(row, 0) = bin.rows;
            bins(row, 1) = bin.events;
            bins(row, 2) = bin.weight.value();
            bins(row, 3) = scored ? bin.weight.over(table.total().weight) : NA_REAL;
            bins(row, 4) = bin.rows ? bin.mean_predicted() : NA_REAL;
            bins(row, 5) = bin.rows ? bin.event_rate() : NA_REAL;
        }
    }
    return Rcpp::List::create(Rcpp::_["bins"] = bins, Rcpp::_["ece"] = ece, Rcpp::_["oe"] = oe);
}
