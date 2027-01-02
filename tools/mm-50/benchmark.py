"""Run from the repository root with Python 3 on macOS or Linux."""
import csv
import os
from pathlib import Path
import statistics
import subprocess
import sys

out = Path("artifacts/mm-50")
runner = Path(__file__).with_name("run.R")


def run(scenario, route):
    proc = subprocess.Popen(["Rscript", "--vanilla", str(runner), scenario, route])
    _, status, usage = os.wait4(proc.pid, 0)
    proc.returncode = os.waitstatus_to_exitcode(status)
    if proc.returncode:
        raise SystemExit(f"{scenario}/{route} exited {proc.returncode}")
    return usage.ru_maxrss * (1 if sys.platform == "darwin" else 1024)


with (out / "measurements.tsv").open("w") as f:
    writer = csv.writer(f, delimiter="\t", lineterminator="\n")
    writer.writerow(["scenario", "route", "r_bytes", "r_allocations", "peak_rss_bytes",
                     "median_ms", "min_ms", "max_ms", "ms1", "ms2", "ms3", "ms4", "ms5"])
    for scenario in ("caret", "large", "single"):
        run(scenario, "verify")
        routes = ["sweep", "direct", "legacy"]
        if scenario == "caret":
            routes.extend(["caret", "yardstick"])
        for route in routes:
            peak = run(scenario, route)
            stem = out / f"{scenario}-{route}"
            times = [round(1000 * float(x), 5) for x in stem.with_suffix(".times").read_text().splitlines()]
            count = size = 0
            with stem.with_suffix(".mem").open() as profile:
                for line in profile:
                    if line[0].isdigit():
                        count += 1
                        size += int(line.split()[0])
            assert count and len(times) == 5
            writer.writerow([scenario, route, size, count, peak,
                             statistics.median(times), min(times), max(times), *times])
            f.flush()
