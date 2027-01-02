"""Lay out pkgdown's rendered reference and article bodies in the ModelMetrics theme.
Run from the package root after tools/site/build.R. Requires Python 3.12+ and lxml.
"""
import base64, html, json, re, posixpath, shutil
from pathlib import Path
from lxml import html as H
from metric_notes import compile_notes, finish_help, native_page, themed_notes
esc=html.escape
here=Path(__file__).parent
assets=here/'assets'
docs=Path('docs')
public=Path('site-output')
public.mkdir(exist_ok=True)
shutil.copytree(assets,public/'assets',dirs_exist_ok=True)
for ext in ('js','css'):
 shutil.copyfile(Path('pkgdown')/('extra.'+ext),public/'assets'/('metrics.'+ext))
groups=json.loads((here/'sections.json').read_text())
chapters=compile_notes(groups)
finish_help(sorted((docs/'reference').glob('*.html')))
GH='https://github.com/JackStat/ModelMetrics'
CRAN='https://cran.r-project.org/package=ModelMetrics'
ver=re.search(r'^Version: (.*)$',Path('DESCRIPTION').read_text(),re.M)[1]
meta={
'start':('Get started','Getting started','Fit a small model, score rows it hasn’t seen, and get a report for all rows and for each group.','modelMetrics auc brier confusionMatrix recall ppv'),
'choosing':('Guide','Which metric should I use?','Every function in one table, with what it tells you, what to give it and what to watch for.','modelMetrics auc brier recall'),
'auc-pairs':('Guide','What AUC counts','Every pair in a small example, why a tie counts half, and what AUC leaves out.','auc gini ranking_curves mauc'),
'calibration':('Guide','Ranking and probability','Two models with the same AUC and different probabilities. Change them and watch each metric.','calibration_table brier logLoss auc'),
'rare-events':('Guide','Accuracy and rare events','Why a rule that never finds anything can have the best accuracy, and what to report instead.','ppv recall confusionMatrix mcc gains_table'),
'performance':('Benchmarks','Where ModelMetrics saves time','Timings and memory use of version 2.0 against 1.x and other packages, and the cases where 1.x is faster.','auc confusionMatrix fScore ce mauc mlogLoss'),
'migration':('Upgrading','Moving from 1.x to 2.0','Every default and result that changes, with the old and new answer side by side.','ce gini tnr mauc mlogLoss logLoss'),
'classics':('Historical datasets','Reproducing the Classics','Nine published studies, with the data to recalculate their results in R.','brier auc ce mcc confusionMatrix mae mse'),
'brier-1950':('Reproducing the Classics','Brier (1950)','Why ten rain forecasts score 0.095 in R and 0.19 in the original paper.','brier brier1950'),
'miller-nicely-1955':('Reproducing the Classics','Miller & Nicely (1955)','2,000 listening trials scored with three definitions of a correct answer.','ce millerNicely1955'),
'box-cox-1964':('Reproducing the Classics','Box & Cox (1964)','Three models for 48 survival times, and the sum of squares in Table 2.','mse rmse boxCox1964'),
'hanley-mcneil-1982':('Reproducing the Classics','Hanley & McNeil (1982)','CT images rated on a five-point scale, and how ties affect an AUC of 89.3%.','auc hanleyMcNeil1982 confusionMatrix'),
'altman-bland-1994':('Reproducing the Classics','Altman & Bland (1994)','344 liver scans, and how prevalence changes what a positive result means.','ppv npv recall tnr confusionMatrix altmanBland1994'),
'm3-2000':('Reproducing the Classics','M3 competition (2000)','Percentage errors of the Naive2 and Theta methods on 3,003 time series.','mae m3First2000'),
'fawcett-2006':('Reproducing the Classics','Fawcett (2006)','A ROC curve built one step at a time from 20 scores.','auc confusionMatrix ce fawcett2006'),
'robin-2011':('Reproducing the Classics','Robin et al. (2011)','Two ROC curves compared at high specificity, using 113 public cases.','auc tnr recall robin2011'),
'chicco-jurman-2020':('Reproducing the Classics','Chicco & Jurman (2020)','Accuracy, F1 and MCC for six confusion matrices.','mcc f1Score ce confusionMatrix chiccoJurman2020'),
'pharma':('Pharma','Binary trial endpoints','Track down why a report says every prediction was wrong.','ce confusionMatrix recall tnr npv brier kappa'),
'credit':('Credit risk','Default probabilities','Two scorecards with the same AUC and very different probabilities.','auc gini brier logLoss'),
'fraud':('Payments','Fraud review capacity','How many alerts to review when each review and each missed fraud has a cost.','ppv recall f1Score fScore mcc'),
'retail':('Retail','Demand forecasting','Two demand forecasts, and why the better one depends on how you measure error.','mae mse rmse msle rmsle'),
'routing':('Customer support','Ticket routing','What happens to log loss when probability columns arrive in a different order.','mauc mlogLoss')}
classics = ['classics'] + [key for key, entry in meta.items() if entry[0]=='Reproducing the Classics']
basics = ['start','choosing','auc-pairs','calibration','rare-events']
industry = [key for key in meta if key not in classics + basics + ['performance','migration']]
datasets = groups['Example data']
def icon(name):
 paths={
 'classics':'M3 4h6q3 0 3 3 0-3 3-3h6v15h-6q-3 0-3 2-1-2-3-2H3zM12 7v14',
 'brier-1950':'M6 14a4 4 0 1 1 1-8 6 6 0 0 1 11 2 3 3 0 0 1 0 6zM8 17l-1 3m6-3-1 3m6-3-1 3',
 'hanley-mcneil-1982':'M3 3v18h18M3 21l2-11 4-5 5-1 7-1M7 17l2-2m3-3 2-2m3-3 2-2',
 'miller-nicely-1955':'M3 10v4m4-8v12m5-15v18m5-14v10m4-7v4',
 'box-cox-1964':'M3 12h18M6 12V6m6 6v6m6-6V4M5 6h2m4 12h2m4-14h2',
 'altman-bland-1994':'M3 3h18v18H3zM8 12h8m-4-4v8',
 'm3-2000':'M3 3v18h18M4 15l5-6 4 3 3-4 5-4M13 12l4 3 4-2',
 'fawcett-2006':'M3 3v18h18M3 17h5v-6h4V7h5V4h4',
 'robin-2011':'M3 3v18h18M3 21l3-12 6-4 9-2M8 3v18',
 'chicco-jurman-2020':'M3 3h18v18H3zM12 3v18M3 12h18M6 7h3m6 10h3',
 'choosing':'M4 5h16M4 12h16M4 19h16M8 3v4m8 3v4m-5 3v4',
 'auc-pairs':'M6 6 18 6M6 6l12 12M6 18h12M6 18 18 6M4 6h.1M4 18h.1M20 6h.1M20 18h.1',
 'calibration':'M3 3v18h18M4 20 20 4M7 13v4m5-10v4m5-3v5',
 'rare-events':'M5 5h.1M12 5h.1M19 5h.1M5 12h.1M19 12h.1M5 19h.1M12 19h.1M19 19h.1M9 12a3 3 0 1 0 6 0 3 3 0 1 0-6 0',
 'performance':'M3 18a10 10 0 1 1 18 0H3ZM12 14l5-6M6 13h1m10 0h1M12 5v2',
 'migration':'M4 7h13m-4-4 4 4-4 4M20 17H7m4-4-4 4 4 4',
 'pharma':'M9 3h6m-5 0v7L4.2 19a1.3 1.3 0 0 0 1.2 2h13.2a1.3 1.3 0 0 0 1.2-2L14 10V3M8 14h8M11 18h.2',
 'credit':'M3 9h18L12 3 3 9ZM5 19h14M3 22h18M6 12v4m6-4v4m6-4v4',
 'fraud':'M12 2 4 5v6q0 7 8 11 8-4 8-11V5zM8.5 11.5 11 14l4.8-5',
 'retail':'M4 8h16l1.5 13h-19L4 8ZM8 10V6a4 4 0 0 1 8 0v4',
 'routing':'M3 13v-2a9 9 0 0 1 18 0v5q0 5-7 5M3 11h4v7H5a2 2 0 0 1-2-2zm18 0h-4v7h2a2 2 0 0 0 2-2z',
 'start':'M3 5q4-2 9 1 5-3 9-1v14q-4-2-9 1-5-3-9-1zM12 6v14',
 'moon':'M20.7 14a8.9 8.9 0 0 1-10.8-11 9 9 0 1 0 10.8 11Z',
 'sun':'M12 2v2m0 16v2M2 12h2m16 0h2M5 5l1.5 1.5m11 11L19 19M5 19l1.5-1.5m11-11L19 5M17 12a5 5 0 1 1-10 0 5 5 0 0 1 10 0Z',
 'search':'M17 10a7 7 0 1 1-14 0 7 7 0 0 1 14 0zm-2 5 6 6',
 'arrow':'M4 12h16m-6-6 6 6-6 6','out':'M6 18 18 6M7 6h11v11',
 'close':'m6 6 12 12M6 18 18 6','menu':'M3 6h18M3 12h18M3 18h18',
 'copy':'M8 8h12v13H8zM15 5V3H4v13h1'}
 return f'<svg class="i {name}" viewBox="0 0 24 24" width="20" height="20" aria-hidden="true" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round"><path d="{paths[name]}"/></svg>'
def ser(node):return H.tostring(node,encoding='unicode',with_tail=False)
def main(path):
 tree=H.fromstring((docs/path).read_text())
 node=tree.xpath('//main')[0]
 for elem in node.xpath('./section[@class="mm-notes"]'):elem.drop_tree()
 for elem in node.xpath('.//*[@class="d-none name" or @class="anchor" or @class="dont-index"]'):elem.drop_tree()
 for elem in node.xpath('.//a[@href]'):
  loc=elem.get('href')
  if loc.startswith(('http','#','mailto:')):continue
  elem.set('href',posixpath.normpath(posixpath.join(posixpath.dirname(path),loc)))
 for elem in node.xpath('.//pre'):
  if elem.xpath('ancestor::div[@class="sourceCode"]') and (elem.get('class') or '').find('sourceCode')<0:
   elem.set('class','console')
  if elem.xpath('./code'):
   elem.text=None
   if elem.text_content().startswith('## '):elem.set('class','console')
 for elem in node.xpath('.//table'):
  elem.set('class','read-table')
 for elem in node.xpath('.//h2'):
  if not elem.get('id'):elem.set('id',re.sub(r'\W+','-',elem.text_content().strip().lower()))
 return node
def nav(path,label,ext=False):
 return f'<a href="{path}">{label}'+(icon('out') if ext else '')+'</a>'
def art(id):return 'articles/'+id+'.html'
def ref(id):return 'reference/'+id+'.html'
def fn(id):return id+('()' if id not in datasets else '')
def names(n,v):return ', '.join(fn(s) for s in ([] if v.get('topic_only') else [n])+v['alias'])
def rl(n):return nav(ref(n),'<code>'+fn(n)+'</code>')
def header():
 return f'''<header><div class="wrap head">
 <a class="brand" href="index.html"><img src="assets/mark.svg" width="35" height="38" alt="">ModelMetrics</a>
 <span class="version" title="Development documentation">{ver} dev</span>
 <nav id="mainnav" aria-label="Primary">{nav(art('start'),'Get started')}{nav(ref('index'),'Reference')}{nav(art('index'),'Articles')}</nav>
 <div class="tools"><button id="lookup" aria-label="Search documentation">{icon('search')}<span>Search</span><kbd>/</kbd></button><button id="theme" aria-label="Toggle light and dark mode">{icon('moon')}{icon('sun')}</button>
 <a class="git" href="{GH}" aria-label="GitHub repository"><svg width="22" height="22" viewBox="0 0 24 24" aria-hidden="true"><path fill="currentColor" d="M12 .8a11.5 11.5 0 0 0-3.64 22.41c.58.11.79-.25.79-.56v-2.16c-3.2.7-3.88-1.36-3.88-1.36-.52-1.34-1.28-1.69-1.28-1.69-1.05-.72.08-.7.08-.7 1.16.08 1.77 1.2 1.77 1.2 1.03 1.77 2.7 1.26 3.36.96.1-.75.4-1.26.73-1.55-2.55-.29-5.24-1.28-5.24-5.7 0-1.25.45-2.28 1.18-3.08-.12-.29-.51-1.46.11-3.04 0 0 .97-.31 3.17 1.18a10.9 10.9 0 0 1 5.77 0c2.2-1.49 3.17-1.18 3.17-1.18.63 1.58.23 2.75.11 3.04a4.32 4.32 0 0 1 1.18 3.08c0 4.43-2.69 5.4-5.25 5.69.41.36.78 1.06.78 2.14v3.17c0 .31.21.67.8.56A11.5 11.5 0 0 0 12 .8Z"/></svg></a>
 <button id="menu" aria-expanded="false" aria-controls="mainnav" aria-label="Menu">{icon('menu')}</button></div></div></header>'''
def newtitle(top,title,desc):
 return f'<div class="eyebrow">{top}</div><h1>{esc(title)}</h1><p class="lead">{esc(desc)}</p>'
def toc(body):
 d=H.fragment_fromstring(body,create_parent='div')
 return '<nav class="toc" aria-label="On this page"><h3>On this page</h3>'+''.join(nav('#'+e.get('id'),esc(e.text_content().strip())) for e in d.xpath('.//h2[@id]'))+'</nav>'
def artlinks(ids):
 return '<div class="guide-list">'+''.join(nav(art(i),icon(i)+'<span>'+meta[i][1]+'</span>') for i in ids)+'</div>'
def minihead(title,url,tag):
 return f'<div class="eyebrow">{nav(url,title)}<b>/</b>{tag}</div>'
pages={}; search=[]
def add(path,title,body,side,cat,extra=''):
 markup=f'<div class="wrap layout {cat}"><main id="content" tabindex="-1">{body}</main><aside>{side}</aside></div>'
 pages[path]=(title,markup)
 plain=H.fragment_fromstring(body,create_parent='div')
 search.append([path,title,extra,' '.join(' '.join(e.text_content().split()) for e in plain.xpath('.//ul[@class="mm-papers"]/li|.//p|.//h2'))[:5200]])
home=main('index.html')
def home_section(anchor):
 sections=home.xpath('.//h2[@id=$anchor]/..',anchor=anchor)
 if len(sections)!=1:
  raise ValueError(f"Expected one homepage section for {anchor}")
 return sections[0]
install=home_section('install-from-cran').xpath('.//pre')[0]
example=home_section('a-first-example').xpath('.//pre')[0]
intro=home.xpath('.//p')[0].text_content().strip()
body=f'''<h1>ModelMetrics</h1><p class="lead">{intro}</p>
<div class="jump">{nav(art('start'),'Get started '+icon('arrow'))}{nav(ref('index'),'Browse the reference '+icon('arrow'))}</div>
<h2 id="roc">Try it on a ROC curve</h2>
<p>Move the cutoff to see how many events you catch and how many false alarms you get. The curve shows every possible cutoff for the same 16 predictions.</p>
{ser(home.xpath('.//div[@data-demo="roc"]')[0])}
<h2 id="first">Run it in R</h2>
<p>These are the same 16 predictions. Code the event as 1, with higher scores for cases more likely to be events. The model puts the event first in 55 of the 64 possible pairs. You can change the scores on the {rl("auc")} page.</p>
{ser(example)}
<p>A tied pair counts as half. To get the classification error, turn the scores into decisions and pass those to {rl("ce")}.</p>
<pre class="sourceCode"><code>z &lt;- as.integer(p &gt; .50)
ce(y, z)
<span class="co">#&gt; [1] 0.25</span></code></pre>
{ser(home_section('from-probabilities-to-decisions'))}
<h2 id="classics">{nav(art('classics'),'Reproducing the Classics '+icon('arrow'))}</h2>
<p>The package includes data from nine published studies, with articles that recalculate their results. Start with {nav(art('brier-1950'),'ten rain forecasts')} or {nav(art('hanley-mcneil-1982'),'109 CT ratings')}.</p>
<h2 id="pick">{nav(art('choosing'),'Which metric should I use? '+icon('arrow'))}</h2>
<p>These are the usual choices. {nav(art('choosing'),'The guide')} has every function in one table, which you can filter by what you predict and what you want to know.</p>'''
for title,ids in [('Compare rankings',['auc','gini']),('Score probabilities',['brier','logLoss']),('Check a decision rule',['confusionMatrix','ce']),('Measure alert quality',['ppv','recall','f1Score']),('Compare multiple classes',['mauc','mlogLoss']),('Evaluate numeric forecasts',['mae','rmse','rmsle']),('Get several metrics at once',['modelMetrics'])]:
 body+='<div class="pick"><span>'+title+'</span><span>'+' · '.join(map(rl,ids))+'</span></div>'
body+=f'''<p>Three short articles explain the choices that go wrong most often.</p><ul>
<li>{nav(art('auc-pairs'),'What AUC counts')}, and why ties count half.</li>
<li>{nav(art('calibration'),'A good ranking isn’t a good probability')}, with probabilities you can change.</li>
<li>{nav(art('rare-events'),'Why accuracy misleads on rare events')}.</li></ul>'''
body+=ser(home_section('reporting-a-problem'))
side=f'''<section><h3>Installation</h3><div class="install">{ser(install)}</div><p class="small">Installs the CRAN release. The historical datasets are only in the development version.</p></section>
<section><h3>Guides</h3>{artlinks(basics)}</section>
<section><h3>{nav(art('classics'),'Reproducing the Classics')}</h3>{artlinks(['brier-1950','hanley-mcneil-1982'])}{nav(art('classics'),'Browse all nine studies '+icon('arrow'))}</section>
<section><h3>Industry guides</h3>{artlinks(industry)}</section>
<section><h3>Performance</h3>{artlinks(['performance'])}</section>
<section class="links"><h3>Package</h3>{nav(CRAN,'View on CRAN',True)}{nav(GH,'Browse source',True)}{nav('authors.html','Authors and citation')}<p class="small">GPL (≥ 2) · Tyler Hunt</p></section>'''
add('index.html','ModelMetrics',body,side,'home','install CRAN introduction ROC')
for k,(sector,short,desc,related) in meta.items():
 path=art(k);tree=main(path);title=' '.join(tree.xpath('.//h1')[0].text_content().split())
 parent = minihead('Reproducing the Classics',art('classics'),k[-4:]) if k in classics[1:] else minihead('Articles',art('index'),sector)
 body=parent+''.join(ser(e) for e in tree)
 side=toc(body)+'<section><h3>Related reference</h3><div class="related">'+''.join(map(rl,related.split()))+'</div></section>'
 guides = [basics[(basics.index(k)+i)%len(basics)] for i in (1,2)] if k in basics else basics[:2]
 if k=='classics':
  guides = ['brier-1950','hanley-mcneil-1982']
 elif k in classics:
  guides = [classics[1 + classics.index(k) % (len(classics)-1)],'classics']
 side+='<section><h3>Read next</h3>'+artlinks(guides)+'</section>'
 add(path,title,body,side,'article',sector+' '+short+' '+related)
body=newtitle('Guides and examples','Articles','Guides to getting started and choosing a metric, benchmarks, the changes from 1.x, nine published studies to reproduce and five industry examples.')
for k,(sector,short,desc,related) in meta.items():
 if k=='classics':body+='<h2 id="classics">Reproducing the Classics</h2>'
 if k==industry[0]:body+='<h2 id="industry">Industry examples</h2>'
 title=pages[art(k)][0]
 body+=f'<a class="story" href="{art(k)}">{icon(k)}<div><span class="eyebrow">{sector}</span><strong>{title}</strong><p>{desc}</p></div>{icon("arrow")}</a>'
add(art('index'),'Articles',body,'<section><h3>Browse by problem</h3>'+artlinks(meta)+'</section>','list','industry guides tutorials')
idx=newtitle('ModelMetrics for R','Function reference','Every function and dataset in the package. Most metric pages have an editable example, the formula and references.')
idx+='<p>'+nav(art('performance'),'Where ModelMetrics saves time '+icon('arrow'))+'</p>'
path=ref('fitted_metrics')
tree=main(path)
title='Metrics for fitted models'
idx+=f'<a class="fnrow" href="{path}"><code>Fitted models</code><span>Which models you can pass directly, and what gets scored</span>{icon("arrow")}</a>'
body=minihead('Reference',ref('index'),'Fitted models')+f'<h1>{title}</h1>'
body+=''.join(ser(e) for e in tree if not e.xpath('.//h1'))
add(path,title,body,toc(body),'topic','glm lm gbm glmerMod randomForest rpart')
for group,listing in groups.items():
 idx+=f'<h2 id="{group.lower().replace(" ","-")}">{group}</h2>'
 for k,t in listing.items():
  path=ref(k); tree=main(path); nm=names(k,t)
  idx+=f'<a class="fnrow" href="{path}"><code>{nm}</code><span>{t["title"]}</span>{icon("arrow")}</a>'
  body=minihead('Reference',ref('index'),group)+f'<h1>{esc(t["title"])}</h1><div class="signature">{nm}</div>'
  if k in datasets:
   body+= ''.join(ser(e) for e in tree if not e.xpath('.//h1'))
   guides=[j for j in classics[1:] if k in meta[j][3].split()]+['classics']
   side=toc(body)+'<section><h3>Used in</h3>'+artlinks(guides)+'</section>'
   add(path,t['title'],body,side,'topic',k+' dataset '+group)
   continue
  parts={};desc=f'<div class="ref-description"><p>{esc(t["desc"])}</p></div>'
  for e in tree:
   if not isinstance(e.tag,str):continue
   if 'ref-description' in e.get('class',''):continue
   if not e.xpath('.//h2'):continue
   head=e.xpath('.//h2')[0];key=head.get('id')
   if key=='ref-usage' and 'S3 method' in e.text_content():
    u=e.xpath('.//code')[0].text_content()
    # pkgdown wraps longer default methods over multiple lines.
    default=next((block.split('\n',1)[-1] for block in u.split('\n\n')
                  if block.startswith('# Default S3 method')),u.splitlines()[0])
    parts[key]=f'<h2 id="ref-usage">Usage</h2><pre class="sourceCode"><code>{esc(default)}</code></pre><details><summary>All fitted-model methods</summary>'+ser(e.xpath('.//pre')[0])+'</details>'
   else:parts[key]=ser(e)
  if k in chapters:
   native_page(docs/path,chapters[k])
   parts.update(themed_notes(chapters[k]))
   parts.pop('references',None)  # the chapter lists the same papers
   desc+='<nav class="metric-jumps" aria-label="Metric guide">'+''.join(
     nav('#'+key,label) for key,label in [('formula','Formula'),('interpretation','Interpretation'),('computation','Performance'),('history','Sources')])+'</nav>'
   desc+=f'<div class="mm-lab" data-metric="{k}"><h2 id="try-it">Try it</h2><noscript>Enable JavaScript to edit the data, or run the R example below.</noscript></div>'
  body+=desc+''.join(parts.pop(n,'') for n in ['formula','interpretation','ref-usage','value','arguments','ref-examples','computation','history','see-also'])+''.join(parts.values())
  ids=[j for j,d in meta.items() if j not in ('choosing','performance','classics','migration') and k in d[3].split()]
  if not ids:ids=['retail'] if group=='Regression' else ['fraud','pharma']
  if k in ('auc','brier'):
   guide = 'brier-1950' if k=='brier' else 'hanley-mcneil-1982'
   ids = [guide]+[j for j in ids if j!=guide]
  side=toc(body)+'<section><h3>In practice</h3>'+artlinks(ids[:3])+'</section>'
  add(path,t['title'],body,side,'topic',nm+' '+group)
add(ref('index'),'Function reference',idx,toc(idx),'list','functions aliases')
tree=main('authors.html');auth=''.join(ser(e) for e in tree)
add('authors.html','Authors and citation',auth,toc(auth),'article','maintainer citation')
copy=icon('copy')
foot=f'<footer class="wrap"><span>Developed by Tyler Hunt</span><span>Built with {nav("https://pkgdown.r-lib.org/","pkgdown")} · {nav("authors.html","Citation")}</span></footer>'
dialog=f'<dialog id="find"><div class="query">{icon("search")}<input type="search" autocomplete="off" aria-label="Search documentation" placeholder="Search metrics and articles"><button aria-label="Close">{icon("close")}</button></div><div id="hits"></div></dialog>'
def shell(path,single):
 title,markup=pages[path]
 title_text='ModelMetrics · Model evaluation in R' if path=='index.html' else esc(title)+' · ModelMetrics'
 prefix='../' if not single and '/' in path else ''
 hdr=header()
 sty=(assets/'site.css').read_text(); js=(assets/'site.js').read_text()
 def data(name):
  mime={'ttf':'font/ttf','svg':'image/svg+xml'}[name.split('.')[-1]]
  return 'data:'+mime+';base64,'+base64.b64encode((assets/name).read_bytes()).decode()
 if single:
  sty+='\n'+Path('pkgdown/extra.css').read_text()
  js=Path('pkgdown/extra.js').read_text()+'\n'+js
  for f in assets.glob('*.ttf'):sty=sty.replace(f.name,data(f.name))
  hdr=hdr.replace('assets/mark.svg',data('mark.svg'))
  embedded=''.join(f'<template data-page="{u}">{m}</template>' for u,(t,m) in pages.items())
  resources='<style>'+sty+'</style><template id="dm-sans-license">'+esc((assets/'OFL.txt').read_text())+'</template>'
  tail=embedded+'<script>'+js+'</script>'
  logo=data('mark.svg')
 else:
  logo='assets/mark.svg'
  resources='<link rel="stylesheet" href="assets/site.css"><link rel="stylesheet" href="assets/metrics.css">'
  tail='<script src="assets/metrics.js"></script><script src="assets/site.js"></script>'
 out=f'''<!DOCTYPE html><html lang="en"><head><meta charset="utf-8"><meta name="viewport" content="width=device-width, initial-scale=1"><title>{title_text}</title><link rel="icon" href="{logo}">{resources}</head>
<body><a class="skip" href="#content">Skip to content</a>{hdr}<div id="view">{markup}</div>{foot}{dialog}<template id="copy">{copy}</template>
<script>const single={json.dumps(single)},currentPath={json.dumps(path)},root={json.dumps(prefix)},allPages={json.dumps(search,ensure_ascii=False).replace("</","<\\/")};</script>{tail}</body></html>'''
 if not single:out=re.sub(r'(href|src)="(?!https?:|#|mailto:)',r'\1="'+prefix,out)
 return out
for path in pages:
 target=public/path;target.parent.mkdir(exist_ok=True)
 target.write_text(shell(path,False))
Path('ModelMetrics-Preview.html').write_text(shell(ref('auc'),True))
shutil.copyfile(docs/'pkgdown.yml',public/'pkgdown.yml')
print('Rendered',len(pages),'pages')
