"""Validate the complete observation matrix before reporting any timing ratios."""
import csv
from itertools import product
import math
from pathlib import Path
from statistics import median, quantiles
import sys

BUILDS = ("cran", "github")
MODES = ("default", "one")
METHODS = ("package", "prototype")
N = ("100000", "1000000", "5000000")
WORK = ("continuous", "skewed", "probability_4dp", "integer_0_1000")


def require(condition, reason):
    if not condition:
        raise ValueError(reason)


def read(path):
    with path.open() as stream:
        return list(csv.DictReader(stream, delimiter="\t"))


def index(rows, fields):
    out = {tuple(row[k] for k in fields): row for row in rows}
    require(len(rows) == len(out), f"Duplicate observation for {fields}")
    return out


def statistics(values):
    q1, mid, q3 = quantiles(values, n=4, method="inclusive")
    return [f"{mid:.6f}", f"{q3 - q1:.6f}"]


def agrees(values, ref):
    # Even changes below tolerance are quarantined if repeated calls disagree.
    return (len(set(values)) == 1 and 0 <= values[0] <= 1 and
            abs(values[0] - ref) < 1e-12)


def review(base):
    output = base / "summary.tsv"
    output.unlink(missing_ok=True)
    fields = ["mode", "n", "workload"]
    memory = index(read(base / "memory.tsv"), ["build", *fields, "method"])
    require(set(memory) == set(product(BUILDS, MODES, N, WORK, METHODS)), "Memory matrix incomplete")
    pins = {}
    checks = []
    summary = []
    repeat_pin = None
    for build in BUILDS:
        inputs = index(read(base / f"{build}-inputs.tsv"), fields)
        trials = index(read(base / f"{build}-trials.tsv"), [*fields, "trial", "method"])
        repeat = index(read(base / f"{build}-repeat.tsv"), ["mode", "trial"])
        require(set(inputs) == set(product(MODES, N, WORK)), "Input matrix incomplete")
        require(set(trials) == set(product(MODES, N, WORK, map(str, range(10)), METHODS)),
                "Warmup or timed pair missing")
        require(set(repeat) == set(product(MODES, map(str, range(1, 101)))), "Issue 29 runs missing")
        for mode in MODES:
            probe = [repeat[mode, str(i)] for i in range(1, 101)]
            ref = float(probe[0]["reference"])
            repeat_pin = repeat_pin or (probe[0]["sha256"], ref)
            require(all((r["sha256"], float(r["reference"])) == repeat_pin for r in probe),
                    "Issue 29 inputs or references changed")
            threads = probe[0]["threads"]
            require(int(threads) >= 1 and (mode != "one" or threads == "1") and
                    all(r["threads"] == threads for r in probe), "Thread setting changed")
            stock = [float(r["auc"]) for r in probe]
            stable = agrees(stock, ref)
            if not stable:
                checks.append(f"{build}/{mode}: issue 29 unstable or incorrect")
            for n, workload in product(N, WORK):
                key = (mode, n, workload)
                item = inputs[key]
                pin = (item["sha256"], item["events"], item["reference"])
                require(pins.setdefault((n, workload), pin) == pin, f"Different inputs for {key}")
                require(item["threads"] == threads, "Unexpected timing thread count")
                ref = float(item["reference"])
                times, valid = [], stable
                for method in METHODS:
                    profile = memory[(build, *key, method)]
                    require(profile["threads"] == threads and int(profile["peak_rss_bytes"]) > 0
                            and int(profile["r_bytes"]) >= 0, "Invalid memory profile")
                    answers = list(map(float, profile["auc"].split(",")))
                    require(len(answers) == 3, "Missing profile result")
                    elapsed = []
                    for r in range(10):
                        row = trials[(*key, str(r), method)]
                        batch = list(map(float, row["aucs"].split(",")))
                        require(len(batch) == (3 if r and n == "100000" else 1), "Incomplete batch")
                        answers.extend(batch)
                        if r:
                            ms = float(row["ms_per_call"])
                            require(math.isfinite(ms) and ms > 0, "Invalid elapsed time")
                            elapsed.append(ms)
                    if not agrees(answers, ref):
                        valid = False
                        checks.append(f"{build}/{mode}/{n}/{workload}/{method}: unstable or incorrect AUC")
                    times.append(elapsed)
                if valid:
                    ratio = median(times[0]) / median(times[1])
                    summary.append([build, mode, threads, n, workload, item["reference"],
                                    *statistics(times[0]), *statistics(times[1]), f"{ratio:.4f}"])
    with output.open("w") as out:
        writer = csv.writer(out, delimiter="\t", lineterminator="\n")
        writer.writerow(["build", "mode", "threads", "n", "workload", "reference",
                         "package_median_ms", "package_iqr_ms", "prototype_median_ms",
                         "prototype_iqr_ms", "package_over_prototype"])
        writer.writerows(summary)
    print(f"{len(summary)} comparable cases. {48 - len(summary)} quarantined.")
    if checks:
        raise ValueError("\n".join(checks))


if __name__ == "__main__":
    review(Path(sys.argv[1]))
