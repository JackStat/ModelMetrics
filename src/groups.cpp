#include <Rcpp.h>
#include <cmath>
#include <vector>
#include "core/areas.hpp"
#include "core/calibration.hpp"
#include "core/loss.hpp"
#include "groups.h"
#include "views.h"

using modelmetrics::Input;
using modelmetrics::Poll;
using modelmetrics::Stretches;

namespace {
// Copy the kept values of each group to its own stretch, in row order.
template<class T, class Value>
void scatter(Value value, T* out, const int* id, const int* keep, R_xlen_t n, std::vector<int> next) {
    for (R_xlen_t i = 0; i < n; ++i)
        if (!keep || keep[i] == TRUE) out[next[id ? id[i] - 1 : 0]++] = value(i);
}

const double* weights_of(SEXP weights, R_xlen_t n) {
    if (Rf_isNull(weights)) return nullptr;
    if (TYPEOF(weights) != REALSXP || Rf_xlength(weights) != n) Rcpp::stop("Invalid weights");
    return REAL(weights);
}
}

// Put the kept rows of each group next to each other. Every kernel can then
// read a group in place. `rows` holds the original row numbers on request.
// [[Rcpp::export(rng = false)]]
Rcpp::List arrange_rows_(Rcpp::List columns, SEXP group, int ng, SEXP keep, R_xlen_t n, bool index) {
    const bool pooled = Rf_isNull(group), every = Rf_isNull(keep);
    if (n > INT_MAX || (pooled ? ng != 1 : ng < 0 || TYPEOF(group) != INTSXP || Rf_xlength(group) != n) ||
        (!every && (TYPEOF(keep) != LGLSXP || Rf_xlength(keep) != n)))
        Rcpp::stop("Invalid group dimensions");
    const int* id = pooled ? nullptr : INTEGER(group);
    const int* kept = every ? nullptr : LOGICAL(keep);
    std::vector<int> start(ng + 1);
    for (R_xlen_t i = 0; i < n; ++i) {
        if (kept && kept[i] != TRUE) continue;
        if (id && (id[i] < 1 || id[i] > ng)) Rcpp::stop("Invalid group index");
        ++start[id ? id[i] : 1];
    }
    for (int g = 0; g < ng; ++g) start[g + 1] += start[g];
    const int total = start[ng];
    const Rcpp::IntegerVector ends(start.begin() + 1, start.end());
    start.pop_back();

    Rcpp::List arranged(columns.size());
    arranged.names() = columns.names();
    for (R_xlen_t j = 0; j < columns.size(); ++j) {
        Rcpp::checkUserInterrupt();
        const SEXP column = columns[j];
        if (Rf_isNull(column)) continue;
        if (Rf_xlength(column) != n) Rcpp::stop("Expected aligned columns");
        const Rcpp::Shield<SEXP> out(Rf_allocVector(TYPEOF(column), total));
        switch (TYPEOF(column)) {
        case REALSXP: { const double* x = REAL(column);
            scatter([x](R_xlen_t i) { return x[i]; }, REAL(out), id, kept, n, start); break; }
        case INTSXP: { const int* x = INTEGER(column);
            scatter([x](R_xlen_t i) { return x[i]; }, INTEGER(out), id, kept, n, start); break; }
        case LGLSXP: { const int* x = LOGICAL(column);
            scatter([x](R_xlen_t i) { return x[i]; }, LOGICAL(out), id, kept, n, start); break; }
        default: Rcpp::stop("Expected a numeric or logical vector");
        }
        arranged[j] = out;
    }
    Rcpp::RObject rows;
    if (index) {
        Rcpp::IntegerVector number(total);
        scatter([](R_xlen_t i) { return static_cast<int>(i) + 1; }, number.begin(), id, kept, n, start);
        rows = number;
    }
    return Rcpp::List::create(Rcpp::_["columns"] = arranged, Rcpp::_["ends"] = ends, Rcpp::_["rows"] = rows);
}

// One value per group. AUC needs a TRUE in `ranked` and the losses a positive
// total. All other values stay missing.
// [[Rcpp::export(rng = false)]]
Rcpp::List group_metrics_(SEXP actual, SEXP predicted, SEXP weights, SEXP ends,
                          Rcpp::NumericVector total, Rcpp::LogicalVector ranked, bool lower,
                          bool brier, bool log_loss, int threads) {
    const R_xlen_t n = Rf_xlength(actual);
    const Stretches rows(ends, n);
    const double* mass = weights_of(weights, n);
    const Input y(actual, n), x(predicted, n), w(mass ? weights : actual, n);
    if (total.size() != rows.count || ranked.size() != rows.count) Rcpp::stop("Invalid group dimensions");
    Rcpp::NumericVector areas(rows.count, NA_REAL), squares(rows.count, NA_REAL), losses(rows.count, NA_REAL);
    double *area = REAL(areas), *square = REAL(squares), *loss = REAL(losses);
    const double* all = REAL(total);
    const int* rank = LOGICAL(ranked);

    modelmetrics::each_group(rows, threads, n, [&](int g, Poll poll) {
        const int first = rows.start(g), size = rows.size(g);
        if ((brier || log_loss) && all[g] > 0) {
            modelmetrics::Residuals gaps(false, true, false);
            modelmetrics::MeanLoss mean(all[g]);
            modelmetrics::each_block(y, x, mass ? &w : nullptr, nullptr, first, size, poll,
                [&](const double* a, const double* b, const double* c, int m) {
                    if (brier) gaps.add(a, b, c, m);
                    if (!log_loss) return;
                    double term[modelmetrics::block_rows];
                    for (int i = 0; i < m; ++i) term[i] = modelmetrics::binomial_loss(a[i] == 1, b[i]);
                    mean.add(term, c, m);
                });
            if (brier) square[g] = gaps.square.mean(all[g]);
            if (log_loss) loss[g] = mean.value();
        }
        if (rank[g] != TRUE) return;
        const double* c = mass ? mass + first : nullptr;
        area[g] = y.at(first, [&](auto* a) {
            return x.at(first, [&](auto* b) {
                return lower ? modelmetrics::pair_area(modelmetrics::Others<decltype(a)>{a}, b, c, size)
                             : modelmetrics::pair_area(a, b, c, size);
            });
        });
    });
    return Rcpp::List::create(Rcpp::_["auc"] = areas, Rcpp::_["brier"] = squares, Rcpp::_["logLoss"] = losses);
}

// Rank each class against the rest within each group. The codes and weights
// are arranged. `rows` finds the scores in their original columns, and NULL
// means that the columns are in the same order as the codes.
// [[Rcpp::export(rng = false)]]
Rcpp::List class_areas_(SEXP code, SEXP scores, Rcpp::IntegerVector columns, SEXP weights,
                        SEXP ends, SEXP rows, int threads) {
    const R_xlen_t n = Rf_xlength(code);
    const Stretches groups(ends, n);
    const double* mass = weights_of(weights, n);
    const int k = columns.size(), ng = groups.count;
    const bool matrix = Rf_isMatrix(scores), direct = Rf_isNull(rows);
    const R_xlen_t height = matrix ? Rf_nrows(scores) :
        TYPEOF(scores) == VECSXP && Rf_length(scores) ? Rf_xlength(VECTOR_ELT(scores, 0)) : -1;
    if (TYPEOF(code) != INTSXP || height < 0 || (!direct && (TYPEOF(rows) != INTSXP || Rf_xlength(rows) != n)) ||
        (direct && height != n) || ng > INT_MAX / std::max(1, k))
        Rcpp::stop("Invalid class dimensions");
    std::vector<Input> x;
    for (int column : columns) {
        if (column < 1 || column > (matrix ? Rf_ncols(scores) : Rf_length(scores)))
            Rcpp::stop("Invalid class column");
        x.push_back(matrix ? Input(scores, height, column - 1) : Input(VECTOR_ELT(scores, column - 1), height));
    }
    const int *label = INTEGER(code), *row = direct ? nullptr : INTEGER(rows);
    for (R_xlen_t i = 0; i < n; ++i)
        if (label[i] < 1 || label[i] > k || (row && (row[i] < 1 || row[i] > height)))
            Rcpp::stop("Invalid class row");

    Rcpp::IntegerMatrix count(ng, k);
    Rcpp::NumericMatrix weight(ng, k), area(ng, k);
    std::fill(area.begin(), area.end(), NA_REAL);
    int* counts = INTEGER(count);
    double *masses = REAL(weight), *areas = REAL(area);
    modelmetrics::each_group(groups, threads, n, [&](int g, Poll) {
        std::vector<modelmetrics::weighted::Sum> sums(mass ? k : 0);
        for (int i = groups.start(g), end = i + groups.size(g); i < end; ++i) {
            ++counts[g + static_cast<R_xlen_t>(ng) * (label[i] - 1)];
            if (mass) sums[label[i] - 1].add(mass[i]);
        }
        for (int j = 0; j < k; ++j) {
            const R_xlen_t at = g + static_cast<R_xlen_t>(ng) * j;
            masses[at] = mass ? sums[j].value() : counts[at];
        }
    });

    const int workers = modelmetrics::worker_count(threads, ng * k, static_cast<double>(n) * k);
    modelmetrics::run_tasks(ng * k, workers, [&](int task, bool main) {
        const int g = task / k, j = task % k, first = groups.start(g), size = groups.size(g);
        const Poll poll = {main};
        if ((task & 63) == 0) poll();
        bool rest = false;
        for (int other = 0; other < k; ++other)
            rest |= other != j && masses[g + static_cast<R_xlen_t>(ng) * other] > 0;
        const R_xlen_t at = g + static_cast<R_xlen_t>(ng) * j;
        if (!rest || !(masses[at] > 0)) return;
        const modelmetrics::Members member = {label + first, j + 1};
        const double* c = mass ? mass + first : nullptr;
        areas[at] = x[j].at(direct ? first : 0, [&](auto* b) {
            if (direct) return modelmetrics::pair_area(member, b, c, size);
            using Score = typename std::remove_const<typename std::remove_pointer<decltype(b)>::type>::type;
            std::vector<Score> score(size);
            for (int i = 0; i < size; ++i) score[i] = b[row[first + i] - 1];
            return modelmetrics::pair_area(member, score.data(), c, size);
        });
    });
    return Rcpp::List::create(Rcpp::_["n"] = count, Rcpp::_["weight"] = weight, Rcpp::_["auc"] = area);
}

// Keep the bin table only on request.
// [[Rcpp::export(rng = false)]]
Rcpp::List calibration_bins_(SEXP actual, SEXP predicted, SEXP weights, SEXP ends,
                             Rcpp::NumericVector edges, bool keep_bins, int threads = 1) {
    const R_xlen_t n = Rf_xlength(actual), k = edges.size() - 1;
    const Stretches rows(ends, n);
    const int ng = rows.count;
    if (k < 1 || k > INT_MAX || ng > INT_MAX / (keep_bins ? k : 1) || edges[0] != 0 || edges[k] != 1)
        Rcpp::stop("Invalid calibration dimensions");
    const double *mass = weights_of(weights, n), *edge = REAL(edges);
    const Input y(actual, n), x(predicted, n);
    Rcpp::NumericMatrix bins(keep_bins ? ng * k : 0, 6);
    Rcpp::NumericVector ece(ng, NA_REAL), oe(ng, NA_REAL);
    const R_xlen_t height = bins.nrow();
    double *table = REAL(bins), *error = REAL(ece), *ratio = REAL(oe);
    const double missing = NA_REAL;
    modelmetrics::each_group(rows, threads, n, [&](int g, Poll poll) {
        modelmetrics::Calibration all(edge, static_cast<int>(k));
        for (int i = rows.start(g), end = i + rows.size(g); i < end; ++i) {
            if ((i & 65535) == 0) poll();
            if (!mass) all.count(y[i] == 1, x[i]);
            else if (mass[i] > 0) all.add(y[i] == 1, x[i], mass[i]);
        }
        if (!mass) all.settle();
        const bool scored = all.total().rows > 0;
        if (scored) {
            error[g] = all.ece();
            const double oe = all.oe();
            if (!std::isnan(oe)) ratio[g] = oe;
        }
        for (int b = 0; keep_bins && b < k; ++b) {
            const modelmetrics::CalibrationBin& bin = all[b];
            const double row[] = {static_cast<double>(bin.rows), static_cast<double>(bin.events), bin.weight.value(),
                                  scored ? bin.weight.over(all.total().weight) : missing,
                                  bin.rows ? bin.mean_predicted() : missing, bin.rows ? bin.event_rate() : missing};
            for (int j = 0; j < 6; ++j) table[g * k + b + j * height] = row[j];
        }
    });
    return Rcpp::List::create(Rcpp::_["bins"] = bins, Rcpp::_["ece"] = ece, Rcpp::_["oe"] = oe);
}
