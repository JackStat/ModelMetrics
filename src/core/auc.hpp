#ifndef MODELMETRICS_AUC_HPP
#define MODELMETRICS_AUC_HPP

#include <algorithm>
#include <cmath>
#include <cstdint>
#include <numeric>
#include <unordered_map>
#include <vector>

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

// Inputs have finite scores, binary labels and both classes. Traverse rows in
// ascending score order, either directly or through a sorted index.
template<class Y, class X, class Row>
double scan_auc(const Y* y, const X* x, int n, Row row) {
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

template<class Y, class X>
double binary_auc(const Y* y, const X* x, int n) {
    std::vector<int> index(n);
    std::iota(index.begin(), index.end(), 0);
    std::sort(index.begin(), index.end(), [x](int a, int b) { return x[a] < x[b]; });
    return scan_auc(y, x, n, [&](int i) { return index[i]; });
}

inline double histogram_auc(const std::vector<AucCounts>& bins, int n) {
    PairCredit credit;
    for (const auto& block : bins) credit.add(block);
    return credit.value(n);
}

template<class Y, class X>
bool grid_auc(const Y* y, const X* x, int n, double& result) {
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
bool sparse_auc(const Y* y, const X* x, int n, double& result) {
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

// A single monotone partition. Only the original scores determine order
// within a bucket. No recursion, score copies or quadratic pair comparisons.
template<class Y, class X>
bool partition_auc(const Y* y, const X* x, int n, double& result) {
    const auto range = std::minmax_element(x, x + n);
    const double low = *range.first, span = static_cast<double>(*range.second) - low;
    if (!std::isfinite(span) || span <= 0) return false;
    const int k = std::min(16384, n / 64 + 1);
    const double scale = k / span;
    if (!std::isfinite(scale) || scale <= 0) return false;
    auto bucket = [=](double score) {
        const double offset = (score - low) * scale;
        return offset >= k ? k - 1 : static_cast<int>(offset);
    };
    std::vector<int> ends(k);
    for (int i = 0; i < n; ++i)
        if (++ends[bucket(x[i])] > n / 4) return false;
    int start = 0;
    for (int& count : ends) {
        const int size = count;
        count = start;
        start += size;
    }
    std::vector<int> index(n);
    for (int i = 0; i < n; ++i) index[ends[bucket(x[i])]++] = i;
    start = 0;
    for (int end : ends) {
        std::sort(index.begin() + start, index.begin() + end,
                  [x](int a, int b) { return x[a] < x[b]; });
        start = end;
    }
    result = scan_auc(y, x, n, [&](int i) { return index[i]; });
    return true;
}

template<class Y, class X>
AucResult fast_auc(const Y* y, const X* x, int n) {
    bool up = true, down = true;
    for (int i = 1; i < n && (up || down); ++i) {
        up &= x[i - 1] <= x[i];
        down &= x[i - 1] >= x[i];
    }
    if (up || down)
        return {scan_auc(y, x, n, [=](int i) { return up ? i : n - 1 - i; }),
                AucRoute::ordered};

    auto fallback = [=]() { return AucResult{binary_auc(y, x, n), AucRoute::fallback}; };
    if (n < 2048) return fallback();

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
    double value;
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
