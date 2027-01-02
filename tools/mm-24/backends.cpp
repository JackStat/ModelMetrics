// Score the same groups under each scheduler. Every backend calls the same
// kernel, which reads one stretch of rows and writes one slot.
#include <algorithm>
#include <chrono>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <functional>
#include <random>
#include <string>
#include <vector>
#include "core/areas.hpp"
#include "core/loss.hpp"
#include "core/workers.hpp"
#ifdef _OPENMP
#include <omp.h>
#endif
#ifdef WITH_TBB
#include <tbb/parallel_for.h>
#include <tbb/partitioner.h>
#include <tbb/task_arena.h>
#endif
using namespace modelmetrics;
using Clock = std::chrono::steady_clock;

struct Score { double auc, brier, loss; };
static Score score(const double* y, const double* p, int n) {
    Residuals gaps(false, true, false);
    MeanLoss mean(n);
    double term[block_rows];
    for (int s = 0; s < n; s += block_rows) {
        const int m = std::min(block_rows, n - s);
        gaps.add(y + s, p + s, nullptr, m);
        for (int i = 0; i < m; ++i) term[i] = binomial_loss(y[s + i] == 1, p[s + i]);
        mean.add(term, nullptr, m);
    }
    return {pair_area(y, p, nullptr, n), gaps.square.mean(n), mean.value()};
}

int main(int argc, char** argv) {
    const int groups = argc > 1 ? std::atoi(argv[1]) : 100;
    std::vector<int> sizes = {5000, 10000, 20000, 40000, 80000, 160000, 1000000};
    std::mt19937_64 random(2402);
    std::uniform_real_distribution<double> u;
    std::vector<double> y(sizes.back()), p(sizes.back());
    for (std::size_t i = 0; i < y.size(); ++i) { p[i] = u(random); y[i] = u(random) < .1 + .6 * p[i]; }

    using Task = std::function<void(int)>;
    struct Backend { const char* name; std::function<void(int, int, const Task&)> run; };
    std::vector<Backend> backends = {
        {"serial", [](int n, int, const Task& task) { for (int i = 0; i < n; ++i) task(i); }},
        {"threads", [](int n, int workers, const Task& task) { run_tasks(n, workers, [&](int i, bool) { task(i); }); }}};
#ifdef _OPENMP
    backends.push_back({"openmp", [](int n, int workers, const Task& task) {
        #pragma omp parallel for schedule(dynamic, 1) num_threads(workers)
        for (int i = 0; i < n; ++i) task(i);
    }});
#endif
#ifdef WITH_TBB
    backends.push_back({"tbb", [](int n, int workers, const Task& task) {
        tbb::task_arena arena(workers);
        arena.execute([&] { tbb::parallel_for(0, n, [&](int i) { task(i); }, tbb::simple_partitioner()); });
    }});
#endif
    std::printf("rows\tgroups\tbackend\tworkers\tmedian_ms\tiqr_ms\tequal\n");
    for (int n : sizes) {
        std::vector<Score> expected(groups), got(groups);
        auto run = [&](const Backend& b, int workers, std::vector<Score>& out) {
            const auto start = Clock::now();
            b.run(groups, workers, [&](int g) {
                const int first = static_cast<int>(static_cast<long long>(n) * g / groups);
                out[g] = score(&y[first], &p[first], static_cast<int>(static_cast<long long>(n) * (g + 1) / groups) - first);
            });
            return std::chrono::duration<double, std::milli>(Clock::now() - start).count();
        };
        run(backends[0], 1, expected);
        struct Case { const Backend* backend; int workers; std::vector<double> ms; bool equal; };
        std::vector<Case> cases;
        for (const Backend& b : backends) for (int workers : {1, 2, 4, 8})
            if (workers == 1 || b.name != std::string("serial")) cases.push_back({&b, workers, {}, true});
        const int batches = n > 200000 ? 21 : 61;
        for (int r = 0; r < batches; ++r) for (std::size_t j = 0; j < cases.size(); ++j) {
            Case& c = cases[r % 2 ? cases.size() - 1 - j : j];
            std::fill(got.begin(), got.end(), Score());
            c.ms.push_back(run(*c.backend, c.workers, got));
            c.equal &= !std::memcmp(got.data(), expected.data(), groups * sizeof(Score));
        }
        for (Case& c : cases) {
            std::sort(c.ms.begin(), c.ms.end());
            std::printf("%d\t%d\t%s\t%d\t%.3f\t%.3f\t%s\n", n, groups, c.backend->name, c.workers, c.ms[c.ms.size() / 2],
                        c.ms[c.ms.size() * 3 / 4] - c.ms[c.ms.size() / 4], c.equal ? "yes" : "NO");
            if (!c.equal) return 1;
        }
    }
}
