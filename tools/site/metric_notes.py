"""Compile the metric chapters once for pkgdown and the self-contained site."""
import json
import re
import subprocess
from html import escape
from pathlib import Path

from lxml import html

HERE = Path(__file__).parent
# This revision contains the audited 1.2.3 implementations and MM-50 timings.
SOURCE = "https://github.com/JackStat/ModelMetrics/blob/6a1e99d6d21186b212ebf6961ea1730ea34ffb07/"
FILES = {
    "auc": ("R/auc.R", "src/auc_.cpp"),
    "gini": ("R/gini.R", "src/gini_.cpp"),
    "brier": ("R/brier.R", "src/confusionMatrix_.cpp"),
    "logLoss": ("R/logLoss.R", "src/logLoss_.cpp"),
    "ce": ("R/ce.R", "src/error.cpp", "src/label_error.h"),
    "mauc": ("R/ModelMetrics.R", "R/auc.R", "src/auc_.cpp"),
    "mlogLoss": ("R/ModelMetrics.R", "src/logLoss_.cpp"),
}
for metric in ("mae", "mse", "rmse", "msle", "rmsle"):
    FILES[metric] = ("R/" + ("mse" if metric == "rmse" else metric) + ".R", "src/error.cpp")

HEADINGS = {
    "Formula": ("formula", "Mathematical foundation"),
    "Interpretation": ("interpretation", "How to read the result"),
    "Computation": ("computation", "How ModelMetrics computes it"),
    "History and sources": ("history", "History and sources"),
}


def references(keys, bibliography):
    items = []
    for key in keys:
        author, title, venue, link = bibliography[key]
        items.append(
            f'<li><strong>{escape(author)}</strong> '
            f'<a href="{escape(link)}">{escape(title)}</a>. '
            f'<span>{escape(venue)}.</span></li>'
        )
    return '<ul class="mm-papers">' + "".join(items) + '</ul>'


def counts():
    return """<details class="mm-counts">
    <summary>Read the four counts at the starting cutoff of 0.60</summary>
    <table><caption>Reference data · 10 observations, 4 events</caption>
    <thead><tr><th>Decision</th><th scope="col">Actual 0</th><th scope="col">Actual 1</th></tr></thead>
    <tbody><tr><th scope="row">Negative</th><td>5 true negatives (TN)</td><td>2 false negatives (FN)</td></tr>
    <tr><th scope="row">Positive</th><td>1 false positive (FP)</td><td>2 true positives (TP)</td></tr></tbody>
    </table></details>"""


def describe_arguments(node, metric, group):
    """Retain pkgdown's argument list and clarify the vector input conventions."""
    descriptions = {
        "...": "Additional arguments supplied to the selected S3 method.",
        "modelObject": "A fitted model of a class shown in Usage. For held-out evaluation, pass aligned outcomes and predictions explicitly.",
        "actual": "Observed outcomes in row order, with 1 for the event and 0 for a non-event.",
        "predicted": "One finite score per row. Higher values indicate stronger evidence for the event.",
        "beta": "Positive weight parameter. Values above 1 favor recall and values below 1 favor precision.",
        "distribution": "Use binomial for binary outcomes. See the Poisson limitations above before scoring counts.",
    }
    inclusive = metric in {"mcc", "tnr", "kappa"}
    descriptions["cutoff"] = ("Scores at or above this value predict 1." if inclusive
                              else "Only scores strictly above this value predict 1.")
    if group == "Regression":
        scale = "finite nonnegative" if metric in {"msle", "rmsle"} else "finite"
        descriptions["actual"] = f"Observed {scale} numeric values."
        descriptions["predicted"] = f"One {scale} forecast per row in the same units and order as the observations."
    elif group == "Multiclass":
        descriptions["actual"] = "Use a factor with explicit class levels. Include every class in the evaluation data."
        values = "scores" if metric == "mauc" else "probabilities with each row summing to one"
        descriptions["predicted"] = f"A matrix or data frame of {values}. Match columns to factor levels in order."
    elif group == "Probability scores":
        descriptions["predicted"] = "One event probability per row, between 0 and 1 inclusive."
        if metric == "logLoss":
            descriptions["actual"] += " For Poisson, use nonnegative integer counts."
            descriptions["predicted"] += " For Poisson, the intended input is the expected count."
    elif metric == "ce":
        return  # This topic already documents the fitted-model caveat.
    for term in node.xpath(".//dt"):
        name = term.text_content().strip()
        if name in descriptions:
            definition = term.getnext()
            if definition is not None and definition.tag == "dd":
                definition.clear()
                definition.text = descriptions[name]


def compile_notes(groups):
    bibliography = json.loads((HERE / "sources.json").read_text())
    chapters = sorted((HERE / "metrics").glob("*.md"))
    # Use native MathML so equations work offline with no JavaScript dependency.
    result = subprocess.run(
        ["pandoc", "--from=markdown-auto_identifiers-smart", "--to=html5",
         "--mathml", "--wrap=none", *chapters],
        check=True, text=True, capture_output=True,
    )
    if result.stderr:
        print(result.stderr)
    root = html.fragment_fromstring(result.stdout, create_parent="div")
    for annotation in root.xpath(".//annotation"):
        annotation.drop_tree()
    notes = {}
    papers = {}
    for node in root:
        if node.tag == "h1":
            metric, *keys = node.text_content().split()
            notes[metric] = {}
            papers[metric] = references(keys, bibliography)
            continue
        if node.tag == "h2":
            section, label = HEADINGS[node.text_content()]
            notes[metric][section] = f'<h2 id="{section}">{label}</h2>'
            continue
        if node.tag == "p" and node.xpath('./math[@display="block"]'):
            node.set("class", "mm-equation")
            node.set("tabindex", "0")
        notes[metric][section] += html.tostring(node, encoding="unicode", with_tail=False)

    for group, topics in groups.items():
        for metric in topics:
            if group == "Example data":
                continue
            sections = notes[metric]
            sections["history"] += papers[metric]
            if group == "Classification":
                sections["formula"] += counts()
            files = FILES.get(metric, ("R/ModelMetrics.R", "src/confusionMatrix_.cpp"))
            links = " · ".join(f'<a href="{SOURCE}{path}">{path}</a>' for path in files)
            sections["computation"] += f'<p class="mm-source">R package source · {links}</p>'
            if metric == "auc":
                sections["computation"] += '<p><a href="../articles/performance.html#auc-benchmarks">Compare 1.x and prototype AUC timings</a> for three sample sizes and four score distributions.</p>'
            else:
                sections["computation"] += '<p><a href="../articles/performance.html">Where ModelMetrics saves time</a> compares the cost of one cutoff with 99.</p>'
            for key in sections:
                sections[key] = '<section class="mm-notes">' + sections[key] + '</section>'
    return notes


def native_page(path, sections):
    """Refresh only our bounded insert on each generated pkgdown topic."""
    content = path.read_text()
    start, end = "<!-- mm-notes:start -->", "<!-- mm-notes:end -->"
    insert = start + "".join(sections.values()) + end
    if start in content:
        before, rest = content.split(start, 1)
        content = before + insert + rest.split(end, 1)[1]
    else:
        # Insert after the pkgdown description and before Usage.
        location = content.index('<h2 id="ref-usage"')
        position = content.rindex("<div ", 0, location)
        content = content[:position] + insert + content[position:]
    path.write_text(content)


def themed_notes(sections):
    return {
        key: re.sub(r'href="([\w-]+\.html)"', r'href="reference/\1"', html_text).replace('href="../articles/', 'href="articles/')
        for key, html_text in sections.items()
    }
