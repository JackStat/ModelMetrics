#include <Rcpp.h>
#include <algorithm>
#include <vector>
#include "core/counts.hpp"
#include "core/curves.hpp"
#include "core/gains.hpp"
#include <climits>

namespace {
struct Mass {
    double negative = 0, positive = 0;
    void add(const Mass& other) {
        negative += other.negative;
        positive += other.positive;
    }
};
struct Block {
    double score;
    Mass mass;
};
}

// Each index list selects one group. Scores and cutoffs have already been
// oriented so that larger means more likely to be the event.
// [[Rcpp::export(rng = false)]]
Rcpp::List threshold_counts_(Rcpp::IntegerVector truth, Rcpp::NumericVector score,
                             Rcpp::NumericVector weight, Rcpp::List groups,
                             Rcpp::NumericVector cutoff, bool inclusive, bool keep_blocks,
                             bool keep_counts = false) {
    const R_xlen_t n = truth.size();
    const R_xlen_t k = cutoff.size();
    // A curves-only request retains the blocks without any fixed cutoffs.
    if ((keep_counts && !keep_blocks) || n > INT_MAX || score.size() != n || weight.size() != n || (!k && !keep_blocks) ||
        k > INT_MAX || groups.size() > INT_MAX / std::max<R_xlen_t>(1, k))
        Rcpp::stop("Invalid threshold dimensions");

    std::vector<int> order(k);
    for (int j = 0; j < k; ++j) {
        if (!R_finite(cutoff[j])) Rcpp::stop("Invalid cutoff");
        order[j] = j;
    }
    if (k > 1)
        std::sort(order.begin(), order.end(), [&](int i, int j) { return cutoff[i] > cutoff[j]; });

    Rcpp::NumericMatrix counts(groups.size() * k, 4);
    Rcpp::IntegerVector sorts(groups.size());
    Rcpp::List blocks(keep_blocks ? groups.size() : 0);
    for (int g = 0; g < groups.size(); ++g) {
        Rcpp::checkUserInterrupt();
        Rcpp::IntegerVector rows = groups[g];
        std::vector<Block> points;
        if (rows.size() > INT_MAX) Rcpp::stop("Too many retained rows");
        points.reserve(rows.size());
        std::vector<Mass> bins(k + 1);
        for (int row : rows) {
            if (row < 1 || row > n) Rcpp::stop("Invalid group index");
            int i = row - 1;
            if ((truth[i] != 0 && truth[i] != 1) || !R_finite(score[i]) ||
                !R_finite(weight[i]) || weight[i] < 0) Rcpp::stop("Invalid retained row");
            if (weight[i] == 0) continue;
            Mass mass;
            (truth[i] ? mass.positive : mass.negative) = weight[i];
            points.push_back({score[i], mass});
        }
        if (points.size() > 1) {
            ++sorts[g];
            std::sort(points.begin(), points.end(), [](const Block& a, const Block& b) {
                return a.score > b.score;
            });
        }

        // A block enters the first passing threshold, or the final overflow bin.
        // Compact in place so ROC and PR share this ordering.
        // Only gains tables need raw counts alongside weighted class mass.
        std::vector<int> cases, events;
        size_t used = 0;
        int j = 0;
        for (size_t i = 0; i < points.size();) {
            const size_t first = i;
            int event_count = 0;
            Block block = points[i];
            modelmetrics::weighted::Sum positive, negative;
            do {
                if (keep_counts && points[i].mass.positive > 0) ++event_count;
                positive.add(points[i].mass.positive);
                negative.add(points[i].mass.negative);
                ++i;
            } while (i < points.size() && points[i].score == block.score);
            if (keep_counts) {
                cases.push_back(static_cast<int>(i - first));
                events.push_back(event_count);
            }
            block.mass.negative = negative.value();
            block.mass.positive = positive.value();
            while (j < k && !modelmetrics::passes(block.score, cutoff[order[j]], inclusive)) ++j;
            if (k) bins[j].add(block.mass);
            if (keep_blocks) points[used++] = block;
        }
        if (keep_blocks) {
            Rcpp::NumericMatrix table(used, keep_counts ? 5 : 3);
            for (size_t i = 0; i < used; ++i) {
                table(i, 0) = points[i].score;
                table(i, 1) = points[i].mass.negative;
                table(i, 2) = points[i].mass.positive;
                if (keep_counts) {
                    table(i, 3) = cases[i];
                    table(i, 4) = events[i];
                }
            }
            blocks[g] = table;
        }

        // Sum both sides directly. Subtraction from a large total would
        // erase small residuals or create spurious nonzero denominators.
        Mass yes, no;
        for (int t = 0; t < k; ++t) {
            yes.add(bins[t]);
            no.add(bins[k - t]);
            int forward = g * k + order[t], backward = g * k + order[k - 1 - t];
            counts(forward, modelmetrics::TP) = yes.positive;
            counts(forward, modelmetrics::FP) = yes.negative;
            counts(backward, modelmetrics::FN) = no.positive;
            counts(backward, modelmetrics::TN) = no.negative;
        }
    }
    return Rcpp::List::create(Rcpp::Named("counts") = counts, Rcpp::Named("sorts") = sorts,
                              Rcpp::Named("blocks") = blocks);
}

// [[Rcpp::export(rng = false)]]
Rcpp::List curve_points_(Rcpp::NumericMatrix blocks, double left, double right) {
    const int n = blocks.nrow();
    if ((blocks.ncol() != 3 && blocks.ncol() != 5) || n == 0 || n == INT_MAX)
        Rcpp::stop("Invalid curve block dimensions");
    Rcpp::NumericVector tp(n + 1), fp(n + 1), fpr(n + 1), tpr(n + 1), precision(n + 1);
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
void put_gains(Rcpp::NumericMatrix& out, int i, const modelmetrics::gains::Measures& row) {
    out(i, 0) = row.weight;
    out(i, 1) = row.event_weight;
    out(i, 2) = row.depth;
    out(i, 3) = row.capture;
    out(i, 4) = row.weight ? row.event_rate : NA_REAL;
    out(i, 5) = row.weight ? row.lift : NA_REAL;
}
}

// [[Rcpp::export(rng = false)]]
Rcpp::List gains_points_(Rcpp::NumericMatrix blocks) {
    const int n = blocks.nrow();
    if (blocks.ncol() != 5 || !n) Rcpp::stop("Invalid gains block dimensions");
    Rcpp::NumericMatrix points(n, 6), bands(10, 6);
    Rcpp::IntegerVector index(10);
    modelmetrics::gains::sweep(&blocks(0, 1), &blocks(0, 2), n,
        [&](int i, const modelmetrics::gains::Measures& row) {
            if ((i & 65535) == 0) Rcpp::checkUserInterrupt();
            put_gains(points, i, row);
        },
        [&](int j, int i, const modelmetrics::gains::Measures& row) {
            index[j] = i + 1;
            put_gains(bands, j, row);
        });
    return Rcpp::List::create(Rcpp::_["points"] = points, Rcpp::_["index"] = index,
                              Rcpp::_["bands"] = bands);
}
