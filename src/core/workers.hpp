#ifndef MODELMETRICS_WORKERS_HPP
#define MODELMETRICS_WORKERS_HPP

#include <algorithm>
#include <atomic>
#include <exception>
#include <mutex>
#include <system_error>
#include <thread>
#include <vector>

namespace modelmetrics {
// Another worker has to save more time than it takes to start. At this many
// rows each, doubling the workers still takes a quarter off the time. See
// tools/mm-24 for the measurements.
constexpr double rows_per_worker = 10000;

inline int worker_count(int requested, int tasks, double rows) {
    const double useful = std::min<double>(std::min(requested, tasks), rows / rows_per_worker);
    return useful < 2 ? 1 : static_cast<int>(useful);
}

// Call task(i, main) once for each i below n. The calling thread takes tasks
// like every other worker and is the only one with `main` set, so only those
// calls may use R. Tasks write to separate memory. The first exception stops
// every worker, and the calling thread rethrows it once they have all ended.
// If the system refuses a thread, the workers that did start do all the work.
template<class Thread = std::thread, class Task>
void run_tasks(int n, int workers, Task task) {
    if (workers <= 1) {
        for (int i = 0; i < n; ++i) task(i, true);
        return;
    }
    std::atomic<int> next(0);
    std::atomic<bool> stop(false);
    std::mutex guard;
    std::exception_ptr error;
    auto work = [&](bool main) {
        try {
            for (int i; !stop && (i = next++) < n; ) task(i, main);
        } catch (...) {
            const std::lock_guard<std::mutex> lock(guard);
            if (!error) error = std::current_exception();
            stop = true;
        }
    };
    std::vector<Thread> threads;
    threads.reserve(workers - 1);
    try {
        while (static_cast<int>(threads.size()) < workers - 1) threads.emplace_back(work, false);
    } catch (const std::system_error&) {
    }
    work(true);
    for (Thread& thread : threads) thread.join();
    if (error) std::rethrow_exception(error);
}
} // namespace modelmetrics
#endif
