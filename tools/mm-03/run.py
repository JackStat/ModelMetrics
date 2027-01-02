"""Run from the repository root with Python 3.9+ on macOS or Linux."""
import csv
import hashlib
import os
from pathlib import Path
import shutil
import subprocess
import sys
import zipfile

HERE = Path(__file__).resolve().parent
COMMIT = "3da8b8452deef2b0775348318b6f035ebf71765a"
CRAN = "5e06f1926aebca5654e1329c66ef19b04058376b2277ebb16e3bf8c208d73457"
KIT = {
    "compare.R": "0005f41c9c1f0d7eb4611bec8102bc12d2f3f36e7ad9c3783dd3260328c615c1",
    "candidate.cpp": "e39736a389186e674d6abff0fe757931bcfc725028e40caea6570ea051f8467c",
    "auc_core.hpp": "177bf61b7725729b08e29affd4750fa4c02f9c031c1a76fe32b101d75d0aae3f",
}
SIZES = ["100000", "1000000", "5000000"]


def prepare(kit, cran, root):
    if hashlib.sha256(cran.read_bytes()).hexdigest() != CRAN:
        raise ValueError("MM-01 CRAN archive mismatch")
    root.mkdir(parents=True)
    proto = root / "prototype"
    proto.mkdir()
    (root / "inputs").mkdir()
    (root / "evidence").mkdir()
    with zipfile.ZipFile(kit) as bundle:
        for name, expected in KIT.items():
            contents = bundle.read("ModelMetrics-2.0-Team/prototype/" + name)
            if hashlib.sha256(contents).hexdigest() != expected:
                raise ValueError("Unrecognized prototype file " + name)
            (proto / name).write_bytes(contents)
    # Preserve the kit generator, smoke tests and reference. Instrument only
    # a disposable copy, after verifying the exact original.
    source = (proto / "compare.R").read_text()
    source = source.replace("unique(c(threads,1L))", 'c("default","one")')
    source = (source[:source.index("run_one <-")] + 'source("measure.R")\n' +
              source[source.index("run_all <-"):])
    (proto / "compare.R").write_text('source("setup.R")\n' + source)
    for name in ("setup.R", "measure.R", "memory.R"):
        shutil.copyfile(HERE / name, proto / name)
    dev = root / "github.tar.gz"
    subprocess.run(["git", "archive", "--format=tar.gz", "--prefix=ModelMetrics/",
                    "-o", str(dev), COMMIT], check=True)
    with (root / "evidence/sources.tsv").open("w") as log:
        print("file", "sha256", sep="\t", file=log)
        for file in (cran, dev):
            print(file.name, hashlib.sha256(file.read_bytes()).hexdigest(), sep="\t", file=log)
        for name, digest in KIT.items():
            print(name, digest, sep="\t", file=log)
    for build, archive in (("cran", cran), ("github", dev)):
        library = root / build
        library.mkdir()
        env = os.environ.copy()
        if Path("/opt/homebrew/opt/libomp/include/omp.h").is_file():
            env["PKG_CPPFLAGS"] = ("-I/opt/homebrew/opt/libomp/include " +
                                   env.get("PKG_CPPFLAGS", "")).strip()
        with (root / (build + "-install.log")).open("w") as log:
            subprocess.run(["R", "CMD", "INSTALL", "--library=" + str(library), str(archive)],
                           env=env, check=True, stdout=log, stderr=subprocess.STDOUT)


def r_session(root, build, script, args, log):
    env = dict(os.environ, MM_BUILD=build, R_LIBS_USER=str(root / build))
    with log.open("a") as stream:
        proc = subprocess.Popen(["Rscript", "--vanilla", script, *args], cwd=root / "prototype",
                                env=env, stdout=stream, stderr=subprocess.STDOUT)
        _, status, usage = os.wait4(proc.pid, 0)
        proc.returncode = os.waitstatus_to_exitcode(status)
        if proc.returncode:
            raise SystemExit(f"{script} failed for {build}. Inspect {log}")
    return usage.ru_maxrss * (1 if sys.platform == "darwin" else 1024)


def run(root):
    evidence = root / "evidence"
    for build in ("cran", "github"):
        print("Timing", build, flush=True)
        r_session(root, build, "compare.R", SIZES, root / (build + ".log"))
    # Separate peak memory by implementation. Never attribute a shared high-water
    # mark from the timing run to one of the two calls.
    with (evidence / "memory.tsv").open("w") as out:
        print("build\tmode\tn\tworkload\tmethod\tthreads\tauc\tr_bytes\tpeak_rss_bytes", file=out)
        for build in ("cran", "github"):
            print("Profiling", build, flush=True)
            with (evidence / (build + "-inputs.tsv")).open() as index:
                for row in csv.DictReader(index, delimiter="\t"):
                    for method in ("package", "prototype"):
                        args = [row[k] for k in ("mode", "n", "workload")] + [method]
                        result = root / "profile.tsv"
                        result.unlink(missing_ok=True)
                        rss = r_session(root, build, "memory.R", args, root / "memory.log")
                        print(build, *args, result.read_text().strip(), rss,
                              sep="\t", file=out, flush=True)
    subprocess.run([sys.executable, str(HERE / "review.py"), str(evidence)], check=True)


if __name__ == "__main__":
    if len(sys.argv) != 4:
        raise SystemExit("Usage: python3 run.py team.zip ModelMetrics_1.2.2.2.tar.gz new_directory")
    kit, cran, root = (Path(s).resolve() for s in sys.argv[1:])
    prepare(kit, cran, root)
    run(root)
