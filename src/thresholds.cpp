#include <Rcpp.h>
#include <algorithm>
#include <climits>
#include <vector>
#include "core/counts.hpp"
#include "core/curves.hpp"
#include "core/gains.hpp"
#include "core/ordering.hpp"
#include "views.h"

namespace {
using modelmetrics::Case;
using modelmetrics::Input;

struct Mass {
    modelmetrics::weighted::Sum negative, positive;
    void add(double mass) { mass > 0 ? positive.add(mass) : negative.add(-mass); }
};

// One row per distinct score, the most event-like first.
Rcpp::NumericMatrix score_blocks(const std::vector<Case>& cases, bool lower, bool counts) {
    const int n = static_cast<int>(cases.size());
    auto at = [&](int i) -> const Case& { return cases[lower ? i : n - 1 - i]; };
    int used = n > 0;
    for (int i = 1; i < n; ++i) used += cases[i - 1].score != cases[i].score;
    Rcpp::NumericMatrix table(used, counts ? 5 : 3);
    for (int i = 0, row = 0; i < n; ++row) {
        const int first = i;
        const double score = at(i).score;
        int events = 0;
        Mass mass;
        do {
            events += at(i).event();
            mass.add(at(i).mass);
        } while (++i < n && at(i).score == score);
        table(row, 0) = score;
        table(row, 1) = mass.negative.value();
        table(row, 2) = mass.positive.value();
        if (counts) {
            table(row, 3) = i - first;
            table(row, 4) = events;
        }
    }
    return table;
}
}

// Each index list selects one group, and NULL selects every row. Fixed
// cutoffs alone need no ordering: each row falls between two of them.
// [[Rcpp::export(rng = false)]]
Rcpp::List threshold_counts_(SEXP actual, SEXP predicted, SEXP weights, Rcpp::List groups,
                             Rcpp::NumericVector cutoff, bool inclusive, bool keep_blocks,
                             bool keep_counts = false, bool lower = false) {
    const R_xlen_t n = Rf_xlength(actual), k = cutoff.size();
    // A curves-only request retains the blocks without any fixed cutoffs.
    if ((keep_counts && !keep_blocks) || n > INT_MAX || (!k && !keep_blocks) ||
        k > INT_MAX || groups.size() > INT_MAX / std::max<R_xlen_t>(1, k))
        Rcpp::stop("Invalid threshold dimensions");
    const bool unit = Rf_isNull(weights);
    const Input y(actual, n), x(predicted, n), w(unit ? actual : weights, n);

    std::vector<int> order(k);
    for (int j = 0; j < k; ++j) {
        if (!R_finite(cutoff[j])) Rcpp::stop("Invalid cutoff");
        order[j] = j;
    }
    std::sort(order.begin(), order.end(), [&](int i, int j) {
        return lower ? cutoff[i] < cutoff[j] : cutoff[i] > cutoff[j];
    });
    std::vector<double> sorted(k);
    for (int j = 0; j < k; ++j) sorted[j] = cutoff[order[j]];

    Rcpp::NumericMatrix counts(groups.size() * k, 4);
    Rcpp::IntegerVector sorts(groups.size());
    Rcpp::List blocks(keep_blocks ? groups.size() : 0);
    for (int g = 0; g < groups.size(); ++g) {
        Rcpp::checkUserInterrupt();
        const bool every = Rf_isNull(groups[g]);
        Rcpp::IntegerVector rows;
        if (!every) rows = groups[g];
        if (rows.size() > INT_MAX) Rcpp::stop("Too many retained rows");
        const int size = static_cast<int>(every ? n : rows.size());
        const int* index = rows.begin();
        for (int i = 0; i < size; ++i) {
            if (!every && (index[i] < 1 || index[i] > n)) Rcpp::stop("Invalid group index");
            const int row = every ? i : index[i] - 1;
            const double truth = y[row], mass = unit ? 1 : w[row];
            if ((truth != 0 && truth != 1) || !std::isfinite(x[row]) || !std::isfinite(mass) || mass < 0)
                Rcpp::stop("Invalid retained row");
        }
        auto read = [&](int i) {
            const int row = every ? i : index[i] - 1;
            const double mass = unit ? 1 : w[row];
            return Case{x[row], y[row] == 1 ? mass : -mass};
        };

        // A row enters the first cutoff it passes, or the final overflow bin.
        std::vector<Mass> bins(k + 1);
        if (!keep_blocks) {
            const modelmetrics::Ladder first(sorted, inclusive, lower);
            for (int i = 0; i < size; ++i) {
                const Case row = read(i);
                if (row.mass != 0) bins[first(row.score)].add(row.mass);
            }
        } else {
            // ROC, precision-recall and gains tables share this ordering.
            const std::vector<Case> cases = modelmetrics::order_cases(size, read);
            sorts[g] = cases.size() > 1;
            const Rcpp::NumericMatrix table = score_blocks(cases, lower, keep_counts);
            for (int i = 0, j = 0; k && i < table.nrow(); ++i) {
                while (j < k && !modelmetrics::passes(table(i, 0), sorted[j], inclusive, lower)) ++j;
                bins[j].negative.add(table(i, 1));
                bins[j].positive.add(table(i, 2));
            }
            blocks[g] = table;
        }

        // Sum both sides directly. Subtraction from a large total would
        // erase small residuals or create spurious nonzero denominators.
        Mass yes, no;
        for (int t = 0; t < k; ++t) {
            yes.negative.add(bins[t].negative.value());
            yes.positive.add(bins[t].positive.value());
            no.negative.add(bins[k - t].negative.value());
            no.positive.add(bins[k - t].positive.value());
            const R_xlen_t forward = g * k + order[t], backward = g * k + order[k - 1 - t];
            counts(forward, modelmetrics::TP) = yes.positive.value();
            counts(forward, modelmetrics::FP) = yes.negative.value();
            counts(backward, modelmetrics::FN) = no.positive.value();
            counts(backward, modelmetrics::TN) = no.negative.value();
        }
    }
    return Rcpp::List::create(Rcpp::Named("counts") = counts, Rcpp::Named("sorts") = sorts,
                              Rcpp::Named("blocks") = blocks);
}

// The points take five vectors as long as the blocks, so build them on request.
// [[Rcpp::export(rng = false)]]
Rcpp::List curve_points_(Rcpp::NumericMatrix blocks, double left, double right, bool points = true) {
    const int n = blocks.nrow();
    if ((blocks.ncol() != 3 && blocks.ncol() != 5) || n == 0 || n == INT_MAX)
        Rcpp::stop("Invalid curve block dimensions");
    const int size = points ? n + 1 : 0;
    Rcpp::NumericVector tp(size), fp(size), fpr(size), tpr(size), precision(size);
    const auto result = modelmetrics::ranking_curves(
        &blocks(0, 1), &blocks(0, 2), n, left, right,
        [&](int i, double events, double others, double x, double y, double pr) {
            if ((i & 65535) == 0) Rcpp::checkUserInterrupt();
            if (!points) return;
            tp[i] = events;
            fp[i] = others;
            fpr[i] = x;
            tpr[i] = y;
            precision[i] = pr;
        });
    return Rcpp::List::create(
        Rcpp::_["tp"] = tp, Rcpp::_["fp"] = fp, Rcpp::_["fpr"] = fpr,
        Rcpp::_["tpr"] = tpr, Rcpp::_["precision"] = precision,
        Rcpp::_["auc"] = result.auc, Rcpp::_["pauc"] = result.pauc,
        Rcpp::_["ks_signed"] = result.ks_signed, Rcpp::_["ks_row"] = result.ks_index + 1,
        Rcpp::_["average_precision"] = result.average_precision,
        Rcpp::_["pr_auc_trapezoid"] = result.pr_auc_trapezoid);
}

namespace {
// Columns of a gains table, filled in place so that R never splits a matrix.
struct Gains {
    Rcpp::NumericVector weight, events, depth, capture, rate, lift;
    explicit Gains(int n) : weight(n), events(n), depth(n), capture(n), rate(n), lift(n) {}
    void put(int i, const modelmetrics::gains::Measures& row) {
        weight[i] = row.weight;
        events[i] = row.event_weight;
        depth[i] = row.depth;
        capture[i] = row.capture;
        rate[i] = row.weight ? row.event_rate : NA_REAL;
        lift[i] = row.weight ? row.lift : NA_REAL;
    }
    Rcpp::List columns() const {
        return Rcpp::List::create(Rcpp::_["weight"] = weight, Rcpp::_["event_weight"] = events,
                                  Rcpp::_["depth"] = depth, Rcpp::_["capture"] = capture,
                                  Rcpp::_["event_rate"] = rate, Rcpp::_["lift"] = lift);
    }
};
}

// [[Rcpp::export(rng = false)]]
Rcpp::List gains_points_(Rcpp::NumericMatrix blocks) {
    const int n = blocks.nrow();
    if (blocks.ncol() != 5 || !n) Rcpp::stop("Invalid gains block dimensions");
    Gains points(n), bands(10);
    Rcpp::IntegerVector index(10), cases(n), events(n);
    int case_count = 0, event_count = 0;
    modelmetrics::gains::sweep(&blocks(0, 1), &blocks(0, 2), n,
        [&](int i, const modelmetrics::gains::Measures& row) {
            if ((i & 65535) == 0) Rcpp::checkUserInterrupt();
            points.put(i, row);
            cases[i] = case_count += static_cast<int>(blocks(i, 3));
            events[i] = event_count += static_cast<int>(blocks(i, 4));
        },
        [&](int j, int i, const modelmetrics::gains::Measures& row) {
            index[j] = i + 1;
            bands.put(j, row);
        });
    return Rcpp::List::create(Rcpp::_["points"] = points.columns(), Rcpp::_["index"] = index,
                              Rcpp::_["bands"] = bands.columns(), Rcpp::_["n"] = cases,
                              Rcpp::_["events"] = events);
}
