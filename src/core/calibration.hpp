#ifndef MODELMETRICS_CALIBRATION_HPP
#define MODELMETRICS_CALIBRATION_HPP

#include <algorithm>
#include <cmath>
#include <limits>
#include <vector>
#include "residuals.hpp"

namespace modelmetrics {
// Sum case, event and forecast mass the same way, so a bin made up only of
// events has a rate of exactly one and a lone bin holds the whole weight.
struct CalibrationBin {
    int rows = 0, events = 0;
    ResidualSum weight, observed, expected;
    void add(bool event, double probability, double mass) {
        ++rows;
        weight.add(1, mass, false);
        expected.add(probability, mass, false);
        if (!event) return;
        ++events;
        observed.add(1, mass, false);
    }
    double event_rate() const { return observed.over(weight); }
    double mean_predicted() const { return expected.over(weight); }
};

// `edges` holds size + 1 increasing values from 0 to 1. Add positive-weight
// rows only. Empty bins stay in the table and carry no mass.
class Calibration {
    const double* edges;
    std::vector<CalibrationBin> bins;
    CalibrationBin all;
public:
    Calibration(const double* edges, int size) : edges(edges), bins(size) {}

    void add(bool event, double probability, double mass) {
        // Search the interior edges only. An interior edge opens the bin on
        // its right, and 1 joins the last bin.
        const double* first = edges + 1;
        const double* last = edges + bins.size();
        bins[std::upper_bound(first, last, probability) - first].add(event, probability, mass);
        all.add(event, probability, mass);
    }

    const CalibrationBin& operator[](int i) const { return bins[i]; }
    const CalibrationBin& total() const { return all; }

    double ece() const {
        ResidualSum gaps;
        for (const CalibrationBin& bin : bins)
            if (bin.rows)
                gaps.add(std::abs(bin.event_rate() - bin.mean_predicted()), bin.weight.value(), false);
        return gaps.over(all.weight);
    }

    // Undefined only if every forecast is exactly zero.
    double oe() const {
        return all.expected.zero() ? std::numeric_limits<double>::quiet_NaN()
                                   : all.observed.over(all.expected);
    }
};
}
#endif
