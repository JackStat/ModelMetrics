# ModelMetrics site build

The site uses pkgdown for reference and article HTML, then applies the custom
theme and adds a single-file preview.

Build from the package root with an installed copy of this checkout:

```sh
R CMD INSTALL --preclean --clean .
Rscript --vanilla tools/site/build.R
python3 tools/site/render.py
```

The R build needs `pkgdown`, `knitr`, and `rmarkdown`; the renderer needs
Python 3, `lxml`, and Pandoc on the executable path. The installed package
version must match `DESCRIPTION`.
The build writes the regular pkgdown site to `docs/`, the themed pages to
`site-output/`, and the standalone preview to `ModelMetrics-Preview.html`.
Those generated outputs are ignored by Git. Keep the font license with the
bundled DM Sans files in `assets/`.

The reference interaction code lives in `pkgdown/extra.js` and
`pkgdown/extra.css`. Article source lives in `vignettes/articles/`; the page
map and custom layout live in `sections.json` and `render.py`. The custom
renderer reads the current checkout's pkgdown pages so reference content stays
connected to package help.

## Writing metric chapters

Edit the Markdown under `tools/site/metrics/`. Each level-one heading gives
the exported name followed by keys from `sources.json`. The four level-two
headings correspond to the formula, interpretation, computation and history.
Use a blockquote for a worked example with the initial lab values. Link to
other metrics by filename. Pandoc renders the equations as offline MathML.

The Python step inserts the same chapters into native reference HTML, themed
pages and the one-file preview. Run it again after any pkgdown rebuild.
The package help files and metric code are separate from these site chapters.
When the implementation changes, review `metric_notes.py` source links,
the documented conventions, the lab logic and the performance article together.
