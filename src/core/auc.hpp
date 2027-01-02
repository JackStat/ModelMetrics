#ifndef MODELMETRICS_AUC_HPP
#define MODELMETRICS_AUC_HPP

#include <algorithm>
#include <cmath>
#include <cstdint>
#include <unordered_map>
#include <vector>
#include "ordering.hpp"

namespace modelmetrics {

// AUC needs pair credit only. Curves require the complete sequence of cutoffs.
enum class AucRoute { ordered, bounded, grid, sparse, partition, fallback };
struct AucResult {
    double value;
    AucRoute route;
};

struct AucCounts {
    int events = 0, others = 0;
    void add(bool event) { event ? ++events : ++others; }
};

struct PairCredit {
    // n <= INT_MAX. Twice the number of cross-class pairs fits in int64.
    std::int64_t lower = 0, twice_wins = 0;
    void add(const AucCounts& block) {
        twice_wins += block.events * (2 * lower + block.others);
        lower += block.others;
    }
    double value(int n) const {
        return static_cast<double>(twice_wins) / (2 * lower * (n - lower));
    }
};

// `y` is anything indexed by row that equals 1 for an event.
// Inputs have finite scores, binary labels and both classes. Traverse rows in
// ascending score order, either directly or through a sorted index.
template<class Y, class X, class Row>
double scan_auc(Y y, const X* x, int n, Row row) {
    PairCredit credit;
    for (int i = 0; i < n; ) {
        const X score = x[row(i)];
        AucCounts block;
        do {
            block.add(y[row(i)] == 1);
            ++i;
        } while (i < n && x[row(i)] == score);
        credit.add(block);
    }
    return credit.value(n);
}

// Twice the wins of the events over the others, where a tie counts as one.
// Comparing every pair needs no branches. Four events at a time give the
// compiler a loop of constant length.
template<class X>
std::int64_t compare_pairs(const X* events, int a, const X* others, int b) {
    std::int64_t wins = 0;
    int i = 0;
    for (; i + 4 <= a; i += 4) {
        std::int64_t count[4] = {};
        for (int j = 0; j < b; ++j) {
            const X score = others[j];
            for (int k = 0; k < 4; ++k) count[k] += (score < events[i + k]) + (score <= events[i + k]);
        }
        wins += count[0] + count[1] + count[2] + count[3];
    }
    for (; i < a; ++i)
        for (int j = 0; j < b; ++j) wins += (others[j] < events[i]) + (others[j] <= events[i]);
    return wins;
}

// For small sets that costs less than sorting, and the bound on the pairs
// keeps the total work linear. Larger sets are sorted in place and merged.
template<class X>
std::int64_t twice_wins(X* events, std::int64_t a, X* others, std::int64_t b) {
    if (!a || !b) return 0;
    if (a <= 4096 && b <= 4096 && a * b <= 32 * (a + b)) {
        const int m = static_cast<int>(a), n = static_cast<int>(b);
        return a <= b ? compare_pairs(events, m, others, n) : 2 * a * b - compare_pairs(others, n, events, m);
    }
    std::sort(events, events + a);
    std::sort(others, others + b);
    std::int64_t wins = 0, below = 0, through = 0;
    for (std::int64_t i = 0; i < a; ++i) {
        while (below < b && others[below] < events[i]) ++below;
        through = std::max(through, below);
        while (through < b && others[through] == events[i]) ++through;
        wins += below + through;
    }
    return wins;
}

inline double pair_share(std::int64_t twice, std::int64_t events, std::int64_t others) {
    return static_cast<double>(twice) / (2 * events * others);
}

// The fallback for every input: copy the scores of each class and sort them.
template<class Y, class X>
double sorted_auc(Y y, const X* x, int n) {
    int events = 0;
    for (int i = 0; i < n; ++i) events += y[i] == 1;
    std::vector<X> scores(n);
    X* next[2] = {scores.data() + events, scores.data()};
    for (int i = 0; i < n; ++i) *next[y[i] == 1]++ = x[i];
    return pair_share(twice_wins(scores.data(), events, scores.data() + events, n - events),
                      events, n - events);
}

inline double histogram_auc(const std::vector<AucCounts>& bins, int n) {
    PairCredit credit;
    for (const auto& block : bins) credit.add(block);
    return credit.value(n);
}

template<class Y, class X>
bool grid_auc(Y y, const X* x, int n, double& result) {
    std::vector<AucCounts> bins(10001);
    std::vector<double> seen(bins.size());
    for (int i = 0; i < n; ++i) {
        const double score = x[i];
        if (score < 0 || score > 1) return false;
        const int slot = static_cast<int>(score * 10000 + 0.5);
        AucCounts& bin = bins[slot];
        if (bin.events || bin.others) {
            if (seen[slot] != score) return false;
        } else seen[slot] = score;
        bin.add(y[i] == 1);
    }
    result = histogram_auc(bins, n);
    return true;
}

template<class Y, class X>
bool sparse_auc(Y y, const X* x, int n, double& result) {
    std::unordered_map<X, AucCounts> bins;
    std::vector<X> keys;
    for (int i = 0; i < n; ++i) {
        AucCounts& bin = bins[x[i]];
        if (!bin.events && !bin.others) {
            if (keys.size() == 1024) return false;
            keys.push_back(x[i]);
        }
        bin.add(y[i] == 1);
    }
    std::sort(keys.begin(), keys.end());
    PairCredit credit;
    for (X key : keys) credit.add(bins.at(key));
    result = credit.value(n);
    return true;
}

// Copy the scores of each class into buckets, so that a bucket is read from
// one short stretch of memory. Ties always share a bucket.
template<class Y, class X>
bool partition_auc(Y y, const X* x, int n, double& result) {
    const auto range = std::minmax_element(x, x + n);
    Buckets bucket;
    if (!bucket.set(*range.first, *range.second, std::min(65536, n / 32 + 1))) return false;
    const int k = bucket.count;
    std::vector<int> ends(2 * k);
    for (int i = 0; i < n; ++i) ++ends[2 * bucket(x[i]) + (y[i] == 1)];
    int start = 0;
    std::int64_t events = 0;
    for (int b = 0; b < k; ++b) {
        if (ends[2 * b] + ends[2 * b + 1] > n / 4) return false;
        events += ends[2 * b + 1];
        for (int j = 2 * b; j < 2 * b + 2; ++j) {
            const int size = ends[j];
            ends[j] = start;
            start += size;
        }
    }
    std::vector<X> scores(n);
    for (int i = 0; i < n; ++i) scores[ends[2 * bucket(x[i]) + (y[i] == 1)]++] = x[i];
    std::int64_t twice = 0, lower = 0;
    start = 0;
    for (int b = 0; b < k; ++b) {
        const int middle = ends[2 * b], end = ends[2 * b + 1];
        twice += 2 * lower * (end - middle) +
            twice_wins(scores.data() + middle, end - middle, scores.data() + start, middle - start);
        lower += middle - start;
        start = end;
    }
    result = pair_share(twice, events, n - events);
    return true;
}

template<class Y, class X>
AucResult fast_auc(Y y, const X* x, int n) {
    bool up = true, down = true;
    for (int i = 1; i < n && (up || down); ++i) {
        up &= x[i - 1] <= x[i];
        down &= x[i - 1] >= x[i];
    }
    if (up || down)
        return {scan_auc(y, x, n, [=](int i) { return up ? i : n - 1 - i; }),
                AucRoute::ordered};

    auto fallback = [=]() { return AucResult{sorted_auc(y, x, n), AucRoute::fallback}; };
    double value;
    if (n < 2048) {
        if (n >= 128 && partition_auc(y, x, n, value)) return {value, AucRoute::partition};
        return fallback();
    }

    // The prefix only selects a candidate. Every selected shortcut checks
    // the whole input and discards partial counts on failed qualification.
    const int sample = 128;
    bool bounded = true, grid = n >= 16384;
    for (int i = 0; i < sample; ++i) {
        const double score = x[i];
        bounded &= score >= 0 && score <= 1000 && score == std::floor(score);
        grid &= score >= 0 && score <= 1 &&
            std::abs(score * 10000 - std::round(score * 10000)) < 1e-8;
    }
    if (bounded) {
        std::vector<AucCounts> bins(1001);
        for (int i = 0; i < n; ++i) {
            const double score = x[i];
            if (score < 0 || score > 1000 || score != std::floor(score)) return fallback();
            bins[static_cast<int>(score)].add(y[i] == 1);
        }
        return {histogram_auc(bins, n), AucRoute::bounded};
    }
    if (grid) {
        if (grid_auc(y, x, n, value)) return {value, AucRoute::grid};
        return fallback();
    }
    X prefix[sample];
    std::copy(x, x + sample, prefix);
    std::sort(prefix, prefix + sample);
    if (std::unique(prefix, prefix + sample) - prefix <= sample - 4) {
        if (sparse_auc(y, x, n, value)) return {value, AucRoute::sparse};
        return fallback();
    }
    if (partition_auc(y, x, n, value)) return {value, AucRoute::partition};
    return fallback();
}

} // namespace modelmetrics
#endif
