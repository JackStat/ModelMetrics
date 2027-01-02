#include <Rcpp.h>
#include <algorithm>
#include <vector>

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
                             Rcpp::NumericVector cutoff, bool inclusive, bool keep_blocks) {
    const R_xlen_t n = truth.size();
    const R_xlen_t k = cutoff.size();
    if (score.size() != n || weight.size() != n || !k ||
        k > INT_MAX || groups.size() > INT_MAX / k)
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
        const bool stream = k == 1 && !keep_blocks;
        std::vector<Block> points;
        if (!stream) points.reserve(rows.size());
        std::vector<Mass> bins(k + 1);
        for (int row : rows) {
            if (row < 1 || row > n) Rcpp::stop("Invalid group index");
            int i = row - 1;
            if ((truth[i] != 0 && truth[i] != 1) || !R_finite(score[i]) ||
                !R_finite(weight[i]) || weight[i] < 0) Rcpp::stop("Invalid retained row");
            if (weight[i] == 0) continue;
            Mass mass;
            (truth[i] ? mass.positive : mass.negative) = weight[i];
            if (stream) {
                bool yes = inclusive ? score[i] >= cutoff[0] : score[i] > cutoff[0];
                bins[yes ? 0 : 1].add(mass);
            } else {
                points.push_back({score[i], mass});
            }
        }
        if (points.size() > 1) {
            ++sorts[g];
            std::sort(points.begin(), points.end(), [](const Block& a, const Block& b) {
                return a.score > b.score;
            });
        }

        // A block enters the first passing threshold, or the final overflow bin.
        // Compact in place so future ROC/PR consumers can reuse this ordering.
        size_t used = 0;
        int j = 0;
        for (size_t i = 0; i < points.size();) {
            Block block = points[i++];
            while (i < points.size() && points[i].score == block.score)
                block.mass.add(points[i++].mass);
            while (j < k && (inclusive ? block.score < cutoff[order[j]]
                                       : block.score <= cutoff[order[j]])) ++j;
            bins[j].add(block.mass);
            if (keep_blocks) points[used++] = block;
        }
        if (keep_blocks) {
            Rcpp::NumericMatrix table(used, 3);
            for (size_t i = 0; i < used; ++i) {
                table(i, 0) = points[i].score;
                table(i, 1) = points[i].mass.negative;
                table(i, 2) = points[i].mass.positive;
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
            counts(forward, 0) = yes.positive;
            counts(forward, 1) = yes.negative;
            counts(backward, 2) = no.positive;
            counts(backward, 3) = no.negative;
        }
    }
    return Rcpp::List::create(Rcpp::Named("counts") = counts, Rcpp::Named("sorts") = sorts,
                              Rcpp::Named("blocks") = blocks);
}
