"""Compare the two snapshots, including errors, warnings and structured return values."""
import json
from pathlib import Path
import sys

root = Path(sys.argv[1])
builds = ["cran-1.2.2.2", "github-1.2.3"]
left, right = [json.loads((root / b / "api.json").read_text()) for b in builds]
if left["inputs"] != right["inputs"]:
    raise ValueError("Different inputs or GLM fits, review before comparing")

report = {"builds": builds, "sections": {}, "runs": {}}
for section in ("exports", "s3", "observations"):
    a, b = left[section], right[section]
    keys = sorted(a.keys() | b.keys())
    changes = {k: {"cran": a.get(k), "github": b.get(k)} for k in keys if a.get(k) != b.get(k)}
    report["sections"][section] = {"identical": len(keys) - len(changes), "changes": changes}
    print(section, len(keys), "compared, differences:", list(changes))

for build in builds:
    folder = root / build
    statuses = {m: int((folder / (m + ".status")).read_text())
                for m in ("install", "api", "caret", "direct")}
    calls = sum(line.startswith("Calling ModelMetrics::auc ")
                for line in (folder / "direct.log").read_text().splitlines())
    report["runs"][build] = {"exit_codes": statuses, "direct_auc_calls": calls}
(root / "comparison.json").write_text(json.dumps(report, indent=2) + "\n")
