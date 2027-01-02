#ifndef MODELMETRICS_GROUPS_H
#define MODELMETRICS_GROUPS_H

#include <Rcpp.h>
#include <climits>
#include <numeric>
#include <vector>
#include "core/workers.hpp"

namespace modelmetrics {
// Arranged rows hold one stretch per group. `ends` has the last row of each.
class Stretches {
    const int* ends;
public:
    const int count;
    Stretches(SEXP x, R_xlen_t n) : ends(TYPEOF(x) == INTSXP ? INTEGER(x) : nullptr), count(Rf_length(x)) {
        bool valid = ends && n <= INT_MAX && (count ? ends[count - 1] == n : n == 0);
        for (int g = 0; valid && g < count; ++g) valid = ends[g] != NA_INTEGER && start(g) <= ends[g];
        if (!valid) Rcpp::stop("Invalid group stretches");
    }
    int start(int g) const { return g ? ends[g - 1] : 0; }
    int size(int g) const { return ends[g] - start(g); }
};

// R may only be asked for an interrupt on its own thread.
struct Poll {
    bool main;
    void operator()() const { if (main) Rcpp::checkUserInterrupt(); }
};

// Call task(g, poll) for every group, on up to `threads` threads. Tasks must
// not use R. Large groups go first, so that none is left for the end.
template<class Task>
void each_group(const Stretches& rows, int threads, double work, Task task) {
    const int workers = worker_count(threads, rows.count, work);
    std::vector<int> order(rows.count);
    std::iota(order.begin(), order.end(), 0);
    if (workers > 1) std::stable_sort(order.begin(), order.end(), [&](int a, int b) { return rows.size(a) > rows.size(b); });
    run_tasks(rows.count, workers, [&](int i, bool main) {
        const Poll poll = {main};
        if ((i & 63) == 0) poll();
        task(order[i], poll);
    });
}
} // namespace modelmetrics
#endif
