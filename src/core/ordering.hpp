#ifndef MODELMETRICS_ORDERING_HPP
#define MODELMETRICS_ORDERING_HPP

#include <algorithm>
#include <cmath>
#include <vector>

namespace modelmetrics {
// Split the range of scores evenly. Rounding is monotone at each step, so a
// higher score never lands in an earlier bucket.
struct Buckets {
    double low = 0, scale = 0;
    int count = 0;
    bool set(double smallest, double largest, int size) {
        low = smallest;
        count = size;
        scale = size / (largest - smallest);
        return std::isfinite(largest - smallest) && std::isfinite(scale) && scale > 0;
    }
    int operator()(double score) const {
        const double offset = (score - low) * scale;
        return offset >= count ? count - 1 : static_cast<int>(offset);
    }
};

// A retained row with positive weight. The sign of the mass holds the class,
// so a sort moves 16 bytes instead of looking up scores by row number.
struct Case {
    double score, mass;
    bool event() const { return mass > 0; }
};
inline bool lower_score(const Case& a, const Case& b) { return a.score < b.score; }

// Order cases by increasing score. `read(i)` returns row i, with zero mass for
// a row to skip. Inputs already in order, either way, need no sort. Otherwise
// deal the rows into buckets and sort within each. A plain sort covers small
// inputs and scores too uneven for buckets.
template<class Read>
std::vector<Case> order_cases(int n, Read read) {
    std::vector<Case> cases;
    int size = 0;
    double smallest = 0, largest = 0, last = 0;
    bool up = true, down = true;
    for (int i = 0; i < n; ++i) {
        const Case row = read(i);
        if (row.mass == 0) continue;
        if (!size++) smallest = largest = last = row.score;
        up &= last <= row.score;
        down &= last >= row.score;
        smallest = std::min(smallest, row.score);
        largest = std::max(largest, row.score);
        last = row.score;
    }
    Buckets bucket;
    std::vector<int> ends;
    bool even = !up && !down && size >= 128 &&
        bucket.set(smallest, largest, std::min(65536, size / 16 + 1));
    if (even) {
        ends.resize(bucket.count);
        for (int i = 0; i < n; ++i) {
            const Case row = read(i);
            if (row.mass != 0) ++ends[bucket(row.score)];
        }
        even = *std::max_element(ends.begin(), ends.end()) <= size / 4;
    }
    if (!even) {
        cases.reserve(size);
        for (int i = 0; i < n; ++i) {
            const Case row = read(i);
            if (row.mass != 0) cases.push_back(row);
        }
        if (up) return cases;
        if (down) std::reverse(cases.begin(), cases.end());
        else std::sort(cases.begin(), cases.end(), lower_score);
        return cases;
    }
    int start = 0;
    for (int& end : ends) {
        const int count = end;
        end = start;
        start += count;
    }
    cases.resize(size);
    for (int i = 0; i < n; ++i) {
        const Case row = read(i);
        if (row.mass != 0) cases[ends[bucket(row.score)]++] = row;
    }
    start = 0;
    for (int end : ends) {
        std::sort(cases.begin() + start, cases.begin() + end, lower_score);
        start = end;
    }
    return cases;
}
}
#endif
