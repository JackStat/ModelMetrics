#ifndef MODELMETRICS_SCAN_HPP
#define MODELMETRICS_SCAN_HPP

#include <cmath>
#include <limits>
#include "../label_error.h"
#include "blocks.hpp"
#include "counts.hpp"

namespace modelmetrics {
// What each row must satisfy and which totals it enters.
struct RowRule {
    bool binary, probability, count, positive, labels, decide;
    double cutoff;
    bool inclusive, lower;
};

// True if no row is missing or breaks the rule. This only selects the fast
// tallies below. The row loop in the bridge takes every other block and
// explains what is wrong.
inline bool clean_block(const double* y, const double* x, const double* w, const int* id,
                        int groups, int n, const RowRule& rule) {
    constexpr double big = std::numeric_limits<double>::max();
    const bool signless = rule.count || rule.positive;
    const auto outside = [n](const double* v, double low, double high) {
        return any_row(n, [=](int i) { return !((v[i] >= low) & (v[i] <= high)); });
    };
    if (rule.binary) {
        if (any_row(n, [=](int i) { return !((y[i] == 0) | (y[i] == 1)); })) return false;
    } else if (outside(y, signless ? 0 : -big, big)) {
        return false;
    }
    if (rule.count && any_row(n, [=](int i) { return y[i] != std::floor(y[i]); })) return false;
    if (outside(x, signless || rule.probability ? 0 : -big, rule.probability ? 1 : big)) return false;
    if (w && outside(w, 0, big)) return false;
    return !id || !any_row(n, [=](int i) { return (id[i] < 1) | (id[i] > groups); });
}

inline void decisions(const double* x, int n, const RowRule& rule, int* yes) {
    const double sign = rule.lower ? -1 : 1, bar = sign * rule.cutoff;
    if (rule.inclusive) each_row(n, [=](int i) { yes[i] = sign * x[i] >= bar; });
    else each_row(n, [=](int i) { yes[i] = sign * x[i] > bar; });
}

// Mass of one group.
struct Tally {
    int rows = 0;
    double total = 0, positive = 0, negative = 0, wrong = 0;
    double cells[4] = {};

    void add(double y, double x, double mass, bool yes, const RowRule& rule) {
        ++rows;
        total += mass;
        if (rule.labels) wrong += mismatch_mass(y, x, mass);
        if (rule.decide) cells[cell(y == 1, yes)] += mass;
        if (rule.binary) (y == 1 ? positive : negative) += mass;
    }

    // A clean block without groups. Whole rows are counted as integers. With
    // weights, adding zero leaves a sum unchanged, so a product with a 0/1
    // indicator replaces the branch and gives the same bits.
    void add(const double* y, const double* x, const double* w, int n, const int* yes,
             const RowRule& rule) {
        rows += n;
        if (!w) {
            const int events = rule.binary ? count_rows(n, [=](int i) { return y[i] == 1; }) : 0;
            total += n;
            if (rule.labels) wrong += count_rows(n, [=](int i) { return y[i] != x[i]; });
            if (rule.decide) {
                const int passed = count_rows(n, [=](int i) { return yes[i]; });
                const int hits = count_rows(n, [=](int i) { return yes[i] & (y[i] == 1); });
                cells[TP] += hits;
                cells[FP] += passed - hits;
                cells[FN] += events - hits;
                cells[TN] += n - events - passed + hits;
            }
            if (rule.binary) {
                positive += events;
                negative += n - events;
            }
            return;
        }
        for (int i = 0; i < n; ++i) total += w[i];
        if (rule.labels) for (int i = 0; i < n; ++i) wrong += w[i] * (y[i] != x[i]);
        if (rule.binary) for (int i = 0; i < n; ++i) {
            positive += w[i] * y[i];
            negative += w[i] * (1 - y[i]);
        }
        if (rule.decide) for (int i = 0; i < n; ++i) {
            const double event = w[i] * y[i], other = w[i] * (1 - y[i]);
            cells[TP] += yes[i] * event;
            cells[FP] += yes[i] * other;
            cells[FN] += (1 - yes[i]) * event;
            cells[TN] += (1 - yes[i]) * other;
        }
    }
};
}
#endif
