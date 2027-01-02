"""Compile the metric chapters once for pkgdown and the self-contained site."""
import json
import re
import subprocess
from html import escape, unescape
from pathlib import Path

from lxml import html

HERE = Path(__file__).parent
# Link to the implementation the metric chapters describe. Move this pin when
# the code changes, and review the Computation sections at the same time.
SOURCE = "https://github.com/JackStat/ModelMetrics/blob/e30d244f37f2b50f2424a30d697d2f0b43d11edb/"
FILES = {
    "auc": ("R/auc.R", "src/core/auc.hpp", "src/core/weighted_auc.hpp"),
    "gini": ("R/gini.R", "R/auc.R", "src/core/auc.hpp"),
    "brier": ("R/brier.R", "R/residuals.R", "src/bridge.cpp", "src/core/residuals.hpp"),
    "logLoss": ("R/logLoss.R", "src/bridge.cpp", "src/core/loss.hpp"),
    "ce": ("R/ce.R", "R/adapters.R", "R/decisions.R", "src/bridge.cpp", "src/label_error.h"),
    "mauc": ("R/ModelMetrics.R", "R/inputs.R", "src/core/auc.hpp", "src/core/weighted_auc.hpp"),
    "mlogLoss": ("R/ModelMetrics.R", "R/inputs.R", "src/columns.cpp", "src/core/loss.hpp"),
}
for metric in ("mae", "mse", "rmse", "msle", "rmsle"):
    FILES[metric] = ("R/" + ("mse" if metric == "rmse" else metric) + ".R",
                     "R/residuals.R", "src/bridge.cpp", "src/core/residuals.hpp")

HEADINGS = {
    "Formula": ("formula", "Formula"),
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
    <summary>Show the four counts at the starting cutoff of 0.60</summary>
    <table><caption>Starting data · 10 observations, 4 events</caption>
    <thead><tr><th>Decision</th><th scope="col">Actual 0</th><th scope="col">Actual 1</th></tr></thead>
    <tbody><tr><th scope="row">Negative</th><td>5 true negatives (TN)</td><td>2 false negatives (FN)</td></tr>
    <tr><th scope="row">Positive</th><td>1 false positive (FP)</td><td>2 true positives (TP)</td></tr></tbody>
    </table></details>"""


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
            if group == "Example data" or topics[metric].get("reference_only"):
                continue
            sections = notes[metric]
            sections["history"] += papers[metric]
            if group == "Classification":
                sections["formula"] += counts()
            files = FILES.get(metric, ("R/ModelMetrics.R", "R/decisions.R", "src/bridge.cpp", "src/core/counts.hpp"))
            links = " · ".join(f'<a href="{SOURCE}{path}">{path}</a>' for path in files)
            sections["computation"] += f'<p class="mm-source">Source code · {links}</p>'
            if metric == "auc":
                sections["computation"] += '<p><a href="../articles/performance.html#auc-benchmarks">See the AUC timings</a> for several sizes and kinds of scores.</p>'
            else:
                sections["computation"] += '<p><a href="../articles/performance.html">Where ModelMetrics saves time</a> has timings against version 1.x and other packages.</p>'
            for key in sections:
                sections[key] = '<section class="mm-notes">' + sections[key] + '</section>'
    return notes


TEX = re.compile(r"\\\((.+?)\\\)|\$\$(.+?)\$\$", re.S)
VERBATIM = re.compile(r"(<(pre|code|script|style)\b.*?</\2>)", re.S)


def finish_help(paths):
    """Finish what pkgdown leaves open in help pages: equations and table headers.

    It writes the TeX of an equation as text, and Rd tables have no header row.
    A second run finds nothing to change.
    """
    pages = {path: path.read_text() for path in paths}
    found = {}
    for content in pages.values():
        for match in TEX.finditer(VERBATIM.sub("", content)):
            found.setdefault(match[0], None)
    if found:
        source = [f"$${unescape(display).strip()}$$" if display else f"${unescape(inline).strip()}$"
                  for inline, display in (TEX.fullmatch(tex).groups() for tex in found)]
        result = subprocess.run(["pandoc", "--from=markdown", "--to=html5", "--mathml", "--wrap=none"],
                                input="\n\n".join(source), check=True, text=True, capture_output=True)
        if result.stderr:
            raise ValueError(result.stderr)
        equations = html.fragment_fromstring(result.stdout, create_parent="div").xpath(".//math")
        if len(equations) != len(found):
            raise ValueError(f"Expected {len(found)} equations and got {len(equations)}")
        for tex, equation in zip(found, equations):
            for annotation in equation.xpath(".//annotation"):
                annotation.drop_tree()
            found[tex] = html.tostring(equation, encoding="unicode", with_tail=False)
    for path, content in pages.items():
        pieces = VERBATIM.split(content)
        # split() returns text, a verbatim element and its tag name in turn.
        pieces[::3] = [TEX.sub(lambda match: found[match[0]], text) for text in pieces[::3]]
        del pieces[2::3]
        done = re.sub(r'(<table class="table table">)(<tr>.*?</tr>)',
                      lambda match: match[1] + match[2].replace("<td>", '<th scope="col">').replace("</td>", "</th>"),
                      "".join(pieces), flags=re.S)
        if done != content:
            path.write_text(done)


def without_section(content, name):
    """Drop one section of a pkgdown topic, up to the start of the next."""
    opening = '<div class="section level2">'
    heading = content.find(f'<h2 id="{name}">')
    if heading < 0:
        return content
    start = content.rindex(opening, 0, heading)
    return content[:start] + content[content.index(opening, heading):]


def native_page(path, sections):
    """Refresh only our bounded insert on each generated pkgdown topic.

    The metric chapter has the formula and the sources, with links, so the
    shorter ones from the help file would say the same twice.
    """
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
        content = without_section(without_section(content, "formula"), "references")
        content = content[:position] + insert + content[position:]
    path.write_text(content)


def themed_notes(sections):
    return {
        key: re.sub(r'href="([\w-]+\.html)"', r'href="reference/\1"', html_text).replace('href="../articles/', 'href="articles/')
        for key, html_text in sections.items()
    }
