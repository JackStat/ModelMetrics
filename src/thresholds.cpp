#include <Rcpp.h>
#include <algorithm>
#include <climits>
#include <limits>
#include <stdexcept>
#include <vector>
#include "core/counts.hpp"
#include "core/curves.hpp"
#include "core/gains.hpp"
#include "core/ordering.hpp"
#include "groups.h"
#include "views.h"

namespace {
using modelmetrics::Case;
using modelmetrics::Input;
using modelmetrics::Poll;
using modelmetrics::Stretches;

struct Mass {
    modelmetrics::weighted::Sum negative, positive;
    void add(double mass) { mass > 0 ? positive.add(mass) : negative.add(-mass); }
};

// Distinct scores of one group, the most event-like first.
int distinct(const std::vector<Case>& cases) {
    int used = !cases.empty();
    for (std::size_t i = 1; i < cases.size(); ++i) used += cases[i - 1].score != cases[i].score;
    return used;
}

// Fill a table of `height` rows with the score and the mass of each class in
// every block. The two optional columns hold its rows and events.
void fill_blocks(const std::vector<Case>& cases, bool lower, bool counts, double* table, R_xlen_t height) {
    const int n = static_cast<int>(cases.size());
    auto at = [&](int i) -> const Case& { return cases[lower ? i : n - 1 - i]; };
    for (int i = 0, row = 0; i < n; ++row) {
        const int first = i;
        const double score = at(i).score;
        int events = 0;
        Mass mass;
        do {
            events += at(i).event();
            mass.add(at(i).mass);
        } while (++i < n && at(i).score == score);
        table[row] = score;
        table[row + height] = mass.negative.value();
        table[row + 2 * height] = mass.positive.value();
        if (counts) {
            table[row + 3 * height] = i - first;
            table[row + 4 * height] = events;
        }
    }
}
}

// Everything that depends on the order of the scores, for each group. Fixed
// cutoffs alone need no ordering: each row falls between two of them. A range
// of false positive rates asks for the areas and gaps under the curves.
// [[Rcpp::export(rng = false)]]
Rcpp::List threshold_counts_(SEXP actual, SEXP predicted, SEXP weights, SEXP ends,
                             Rcpp::NumericVector cutoff, bool inclusive, bool keep_blocks,
                             bool keep_counts = false, bool lower = false,
                             Rcpp::Nullable<Rcpp::NumericVector> range = R_NilValue, int threads = 1) {
    const R_xlen_t n = Rf_xlength(actual), k = cutoff.size();
    const Stretches rows(ends, n);
    const int ng = rows.count;
    const bool curves = range.isNotNull(), order_rows = keep_blocks || curves;
    const Rcpp::NumericVector limits(curves ? Rcpp::NumericVector(range) : Rcpp::NumericVector(2));
    // A curves-only request has no fixed cutoffs.
    if ((keep_counts && !keep_blocks) || (!k && !order_rows) || limits.size() != 2 ||
        k > INT_MAX || ng > INT_MAX / std::max<R_xlen_t>(1, k))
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

    Rcpp::NumericMatrix counts(ng * k, 4);
    Rcpp::List summary(curves ? 6 : 0);
    double* areas[6] = {};
    for (int j = 0; j < summary.size(); ++j) {
        const Rcpp::NumericVector values(ng, NA_REAL);
        summary[j] = values;
        areas[j] = REAL(values);
    }
    if (curves) summary.names() = Rcpp::CharacterVector::create(
        "auc", "pauc", "ks_signed", "ks_threshold", "average_precision", "pr_auc_trapezoid");
    Rcpp::IntegerVector sorts(ng);
    Rcpp::List blocks(keep_blocks ? ng : 0);
    double* cells = REAL(counts);
    const double left = limits[0], right = limits[1];
    int* sorted_groups = INTEGER(sorts);
    std::vector<std::vector<Case>> cases(order_rows ? ng : 0);
    std::vector<int> height(cases.size());
    std::vector<double*> tables(blocks.size());

    auto check = [&](int g) {
        for (int i = rows.start(g), end = i + rows.size(g); i < end; ++i) {
            const double truth = y[i], mass = unit ? 1 : w[i];
            if ((truth != 0 && truth != 1) || !std::isfinite(x[i]) || !std::isfinite(mass) || mass < 0)
                throw std::invalid_argument("Invalid retained row");
        }
    };
    auto read_row = [&](int g) {
        return [&, first = rows.start(g)](int i) {
            const int row = first + i;
            const double mass = unit ? 1 : w[row];
            return Case{x[row], y[row] == 1 ? mass : -mass};
        };
    };
    auto arrange = [&](int g, Poll) {
        check(g);
        cases[g] = modelmetrics::order_cases(rows.size(g), read_row(g));
        sorted_groups[g] = cases[g].size() > 1;
        height[g] = distinct(cases[g]);
    };
    auto score = [&](int g, Poll) {
        // A row enters the first cutoff it passes, or the final overflow bin.
        std::vector<Mass> bins(k + 1);
        if (!order_rows) {
            check(g);
            const modelmetrics::Ladder first(sorted, inclusive, lower);
            const auto read = read_row(g);
            for (int i = 0; i < rows.size(g); ++i) {
                const Case row = read(i);
                if (row.mass != 0) bins[first(row.score)].add(row.mass);
            }
        } else {
            // ROC, precision-recall and gains tables share this ordering.
            const int m = height[g];
            std::vector<double> own(keep_blocks ? 0 : 3 * static_cast<std::size_t>(m));
            double* table = keep_blocks ? tables[g] : own.data();
            fill_blocks(cases[g], lower, keep_counts, table, m);
            std::vector<Case>().swap(cases[g]);
            const double *negative = table + m, *positive = negative + m;
            bool others = false, events = false;
            for (int i = 0, j = 0; i < m; ++i) {
                others |= negative[i] > 0;
                events |= positive[i] > 0;
                if (!k) continue;
                while (j < k && !modelmetrics::passes(table[i], sorted[j], inclusive, lower)) ++j;
                bins[j].negative.add(negative[i]);
                bins[j].positive.add(positive[i]);
            }
            if (curves && others && events) {
                const auto z = modelmetrics::ranking_curves(negative, positive, m, left, right,
                    [](int, double, double, double, double, double) {});
                const double start = (lower ? -1 : 1) * std::numeric_limits<double>::infinity();
                const double row[] = {z.auc, z.pauc, z.ks_signed, z.ks_index ? table[z.ks_index - 1] : start,
                                      z.average_precision, z.pr_auc_trapezoid};
                for (int j = 0; j < 6; ++j) areas[j][g] = row[j];
            }
        }

        // Sum both sides directly. Subtraction from a large total would
        // erase small residuals or create spurious nonzero denominators.
        Mass yes, no;
        for (int t = 0; t < k; ++t) {
            yes.negative.add(bins[t].negative.value());
            yes.positive.add(bins[t].positive.value());
            no.negative.add(bins[k - t].negative.value());
            no.positive.add(bins[k - t].positive.value());
            double *forward = cells + g * k + order[t], *backward = cells + g * k + order[k - 1 - t];
            forward[modelmetrics::TP * ng * k] = yes.positive.value();
            forward[modelmetrics::FP * ng * k] = yes.negative.value();
            backward[modelmetrics::FN * ng * k] = no.positive.value();
            backward[modelmetrics::TN * ng * k] = no.negative.value();
        }
    };
    if (keep_blocks) {
        // R allocates the tables, so the sizes have to be known first.
        modelmetrics::each_group(rows, threads, n, arrange);
        for (int g = 0; g < ng; ++g) {
            const Rcpp::NumericMatrix table(Rcpp::no_init(height[g], keep_counts ? 5 : 3));
            blocks[g] = table;
            tables[g] = REAL(table);
        }
        modelmetrics::each_group(rows, threads, n, score);
    } else {
        modelmetrics::each_group(rows, threads, n, [&](int g, Poll poll) {
            if (curves) arrange(g, poll);
            score(g, poll);
        });
    }
    return Rcpp::List::create(Rcpp::_["counts"] = counts, Rcpp::_["sorts"] = sorts,
                              Rcpp::_["blocks"] = blocks, Rcpp::_["curves"] = summary);
}

// [[Rcpp::export(rng = false)]]
Rcpp::List curve_points_(Rcpp::NumericMatrix blocks, double left, double right) {
    const int n = blocks.nrow();
    if ((blocks.ncol() != 3 && blocks.ncol() != 5) || n == 0 || n == INT_MAX)
        Rcpp::stop("Invalid curve block dimensions");
    const int size = n + 1;
    Rcpp::NumericVector tp(size), fp(size), fpr(size), tpr(size), precision(size);
    const auto result = modelmetrics::ranking_curves(
        &blocks(0, 1), &blocks(0, 2), n, left, right,
        [&](int i, double events, double others, double x, double y, double pr) {
            if ((i & 65535) == 0) Rcpp::checkUserInterrupt();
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
