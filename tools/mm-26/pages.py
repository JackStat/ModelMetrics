"""Check links, anchors and basic accessibility on every page of both site builds.

Run from the root after tools/ci/preview.R and tools/site/render.py. Add
--external to request each outside link as well. Needs Python 3 and lxml.
"""
import re
import subprocess
import sys
from collections import defaultdict
from concurrent.futures import ThreadPoolExecutor
from pathlib import Path
from urllib.parse import unquote, urldefrag

from lxml import html


def problems(page, tree, ids, outside):
    """Yield one line per problem on a page."""
    for node in tree.xpath('//a[@href] | //link[@href] | //img[@src] | //script[@src]'):
        link = node.get('href') or node.get('src')
        if link.startswith(('http:', 'https:', '//')):
            if node.tag == 'a':
                outside[link].add(str(page))
            continue
        if link.startswith(('mailto:', 'data:', 'javascript:')):
            continue
        path, anchor = urldefrag(link)
        target = (page.parent / unquote(path)).resolve() if path else page.resolve()
        if target.is_dir():
            target = target / 'index.html'
        if not target.is_file():
            yield f'link to a missing file, {link}'
        elif anchor and target.suffix == '.html' and unquote(anchor) not in ids(target):
            yield f'link to a missing heading, {link}'
    main = (tree.xpath('//main') or [tree])[0]
    levels = [int(h.tag[1]) for h in main.iter('h1', 'h2', 'h3', 'h4', 'h5', 'h6')]
    if levels.count(1) != 1:
        yield f'{levels.count(1)} main headings'
    for before, after in zip(levels, levels[1:]):
        # pkgdown's own list of articles starts with a third-level heading.
        if after > before + 1 and page != Path('docs/articles/index.html'):
            yield f'heading level {before} is followed by {after}'
    seen = set()
    for name in tree.xpath('//@id'):
        if name in seen:
            yield f'two elements with the id {name}'
        seen.add(name)
    if not tree.get('lang'):
        yield 'no language'
    if not (tree.findtext('.//title') or '').strip():
        yield 'no title'
    for image in tree.xpath('//img[not(@alt)]'):
        yield f'image without a text alternative, {image.get("src", "")[:60]}'
    for field in tree.xpath('//input[not(@type="hidden")] | //select | //textarea'):
        labelled = field.get('aria-label') or field.get('aria-labelledby') or field.xpath('ancestor::label')
        if not labelled and not (field.get('id') and tree.xpath('//label[@for=$name]', name=field.get('id'))):
            yield f'{field.tag} without a label'
    for panel in tree.xpath('//*[@data-demo="roc" or contains(@class, "what-if") or contains(@class, "mm-picker") '
                            'or contains(@class, "mm-bench") or contains(@class, "mm-lab")]'):
        if not panel.text_content().strip():
            yield f'interactive panel with nothing to read before the script runs, {panel.get("class")}'
    for control in tree.xpath('//button | //a[@href]'):
        name = control.get('aria-label') or control.get('title') or control.text_content().strip() \
            or control.xpath('.//img[@alt!=""]')
        if not name and control.get('aria-hidden') != 'true':
            yield f'{control.tag} without a name, {control.get("href", "")}'
    shown = ' '.join(main.xpath('.//text()[not(ancestor::pre or ancestor::code or ancestor::script)]'))
    if re.search(r'\\\(|\$\$|\\(frac|mathrm|sum)\b', shown):
        yield 'an equation shown as TeX'
    for table in main.iter('table'):
        if not table.xpath('.//th'):
            yield f'table without header cells, {" ".join(table.text_content().split())[:50]}'


def answers(link):
    """The status of an outside link. Publishers often refuse scripts with 403."""
    reply = subprocess.run(['curl', '-sL', '-o', '/dev/null', '-A', 'Mozilla/5.0 (link check)', '--max-time', '30',
                            '-w', '%{http_code}', link], capture_output=True, text=True)
    return reply.stdout if reply.returncode == 0 else f'curl error {reply.returncode}'


def main():
    outside, failed = defaultdict(set), 0
    for root in map(Path, ('docs', 'site-output')):
        pages = sorted(root.rglob('*.html'))
        if not pages:
            sys.exit(f'No pages in {root}')
        trees = {page.resolve(): html.parse(str(page)).getroot() for page in pages}
        names = {page: set(tree.xpath('//@id | //a/@name')) for page, tree in trees.items()}
        for page in pages:
            for problem in problems(page, trees[page.resolve()], lambda target: names.get(target, set()), outside):
                print(f'{page}: {problem}')
                failed += 1
        print(f'{root}: {len(pages)} pages')
    print(f'{len(outside)} different outside links')
    if '--external' in sys.argv:
        links = sorted({urldefrag(link)[0] for link in outside})
        with ThreadPoolExecutor(8) as pool:
            for link, status in zip(links, pool.map(answers, links)):
                print(status, link, sep='\t')
    if failed:
        sys.exit(f'{failed} problems')


main()
