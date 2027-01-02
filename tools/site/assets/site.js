'use strict';
const $=(s,e=document)=>e.querySelector(s), $$=(s,e=document)=>Array.from(e.querySelectorAll(s));
const view=$('#view'), dialog=$('#find'), field=$('input',dialog), menu=$('#menu'), nav=$('#mainnav');
let page=currentPath,observer;
function theme(t){document.documentElement.dataset.theme=t;$('#theme').setAttribute('aria-pressed',t==='dark')}
try{theme(localStorage.getItem('mmAppearance')||(matchMedia('(prefers-color-scheme:dark)').matches?'dark':'light'))}catch(e){theme('light')}
$('#theme').onclick=()=>{theme(document.documentElement.dataset.theme==='dark'?'light':'dark');try{localStorage.setItem('mmAppearance',document.documentElement.dataset.theme)}catch(e){}};
function toggleMenu(on){nav.classList.toggle('open',on);menu.setAttribute('aria-expanded',String(on))}
menu.onclick=()=>toggleMenu(!nav.classList.contains('open'));
// The same search index is available online and from a local HTML file.
function results(){
 const q=field.value.trim().toLowerCase().split(/\s+/);
 const hits=allPages.map(([path,title,info,body])=>{
   const t=title.toLowerCase(),m=info.toLowerCase(),b=body.toLowerCase();
   const points=q.map(w=>m.split(/[ ,]+/).includes(w+'()')?15:t.startsWith(w)?10:t.includes(w)?6:m.includes(w)?4:b.includes(w)?1:0);
   return {path,title,info,score:points.includes(0)?0:points.reduce((a,b)=>a+b,0)}
 }).filter(x=>x.score).sort((a,b)=>b.score-a.score);
 const list=$('#hits');list.replaceChildren();
 if(!hits.length)list.innerHTML='<p>No matching topic. Try “recall” or “pharma”.</p>';
 hits.forEach(x=>{const a=document.createElement('a'),s=document.createElement('small');a.href=root+x.path;a.textContent=x.title;s.textContent=x.info;a.append(s);list.append(a)});
}
function find(){toggleMenu(false);dialog.showModal();field.value='';results();field.focus()}
$('#lookup').onclick=find;field.oninput=results;
$('button',dialog).onclick=()=>dialog.close();dialog.onclick=e=>{if(e.target===dialog)dialog.close()};
document.addEventListener('keydown',e=>{
 if(dialog.open){
  const hits=$$('#hits a'),n=hits.indexOf(document.activeElement);
  if(e.key==='Enter'&&e.target===field){e.preventDefault();hits[0]?.click()}
  if(e.key==='ArrowDown'||e.key==='ArrowUp'){e.preventDefault();const next=n+(e.key==='ArrowDown'?1:-1);(hits[next]||field).focus()}
 }else if((e.key==='/'&&!['INPUT','SELECT'].includes(e.target.tagName))||((e.ctrlKey||e.metaKey)&&e.key==='k')){e.preventDefault();find()}
 else if(e.key==='Escape')toggleMenu(false)
});
function initCopy(){
 $$('pre:not(.console)',view).forEach(pre=>{
   if(!pre.querySelector('code')&&!pre.textContent.startsWith('@Manual'))return;
   const wrap=document.createElement('div');wrap.className='codewrap';pre.before(wrap);wrap.append(pre);
   const btn=document.createElement('button');btn.className='copy';btn.setAttribute('aria-label','Copy code');btn.title='Copy code';
   const orig=$('#copy').innerHTML;btn.innerHTML=orig;wrap.append(btn);
   btn.onclick=async()=>{
    const text=pre.textContent.split('\n').filter(l=>!l.trimStart().startsWith('#>')).join('\n').trim();
    let ok=false;
    try{await navigator.clipboard.writeText(text);ok=true}catch(e){
      const area=document.createElement('textarea');area.value=text;area.style.position='fixed';area.style.left='-1000px';document.body.append(area);area.select();
      try{ok=document.execCommand('copy')}catch(e){}area.remove();btn.focus();
    }
    if(!ok){const range=document.createRange();range.selectNodeContents(pre);const sel=window.getSelection();sel.removeAllRanges();sel.addRange(range)}
    btn.textContent=ok?'Copied':'Selected';btn.setAttribute('aria-label',btn.textContent);
    setTimeout(()=>{btn.innerHTML=orig;btn.setAttribute('aria-label','Copy code')},1600)
   };
 })
}
// Scores in hundredths avoid floating-point equality surprises at the cutoff.
function roc(e){
 const y=[0,0,0,1,0,0,0,1,0,1,1,0,1,1,1,1], p=y.map((_,i)=>3+6*i);
 const x=k=>54+41*k, h=k=>240-28*k;
 let grid='',path='M54 240',t=0,f=0,wins=0;
 for(let i=0;i<=8;i+=2){
  const v=i===0?'0':i===8?'1':(i/8).toFixed(2);
  grid+='<path stroke="var(--rule)" d="M54 '+h(i)+'H382M'+x(i)+' 16V240"/><text x="'+x(i)+'" y="261" text-anchor="middle">'+v+'</text><text x="43" y="'+(h(i)+4)+'" text-anchor="end">'+v+'</text>';
 }
 for(let i=y.length-1;i>=0;i--){if(y[i]){t++;wins+=8-f}else f++;path+=' L'+x(f)+' '+h(t)}
 e.innerHTML='<div class="roc-box"><svg class="graph" viewBox="0 0 405 294" role="img" aria-label="Stepwise ROC curve over 16 scores, with a dotted diagonal for random ranking. The orange point marks the current cutoff.">'+
 '<defs><linearGradient id="fill" x1="0" x2="0" y1="0" y2="1"><stop stop-color="var(--highlight)" stop-opacity=".22"/><stop offset="1" stop-color="var(--highlight)" stop-opacity=".04"/></linearGradient></defs>'+
 grid+'<path d="'+path+' L382 240Z" fill="url(#fill)"/><path d="M54 240L382 16" fill="none" stroke="var(--dim)" stroke-width="1.4" stroke-dasharray="5 5" opacity=".65"/>'+
 '<path d="'+path+'" fill="none" stroke="var(--accent)" stroke-width="3.6" stroke-linejoin="round" stroke-linecap="round"/>'+
 '<path class="guides" fill="none" stroke="var(--dot)" stroke-width="1.6" stroke-dasharray="4 4"/><circle class="marker" r="6.6" fill="var(--dot)" stroke="var(--bg)" stroke-width="2.5"/>'+
 '<text class="axis" x="218" y="286" text-anchor="middle">False positive rate</text><text class="axis" x="-128" y="12" transform="rotate(-90)" text-anchor="middle">True positive rate</text></svg>'+
 '<div class="readout"><div><span>ROC AUC</span><strong class="auc-value">'+(wins/64).toFixed(3)+'</strong></div>'+
 '<div><div class="slab"><label for="cut">Cutoff</label><output for="cut"></output></div><input id="cut" type="range" min="0" max="100" value="50" step="1"></div>'+
 '<div class="slab count"><span>True positives</span><b id="tp"></b></div><div class="slab count"><span>False positives</span><b id="fp"></b></div></div></div>'+
 '<p class="hint" aria-live="polite"></p>';
 const input=$('input',e);
 input.oninput=()=>{
  const k=+input.value;let tp=0,fp=0;
  y.forEach((v,i)=>{if(p[i]>k){if(v)tp++;else fp++}});
  const v=(k/100).toFixed(2);
  $('output',e).textContent=v;input.setAttribute('aria-valuetext',v);
  $('.marker',e).setAttribute('cx',x(fp));$('.marker',e).setAttribute('cy',h(tp));
  $('.guides',e).setAttribute('d','M54 '+h(tp)+'H'+x(fp)+'V240');
  $('#tp',e).textContent=tp+' of 8';$('#fp',e).textContent=fp+' of 8';
  $('.hint',e).textContent='Scores above '+v+' are positive. Recall is '+(tp*12.5)+'% and the false positive rate is '+(fp*12.5)+'%.';
 };input.oninput();
}
function trial(e){
 e.innerHTML='<div class="exercise"><div class="slab"><h3>Week-12 classifications</h3><label>Rule <select><option value="gt">p &gt; 0.50</option><option value="ge">p ≥ 0.50</option></select></label></div><div class="cells"></div><p aria-live="polite"></p></div>';
 const sel=$('select',e);
 sel.onchange=()=>{
  const y=[1,0,1,1,0,0,1,0,0,1,0,1],p=[92,64,81,50,28,48,70,10,23,68,36,44];
  let misses=0;
  $('.cells',e).innerHTML=y.map((v,i)=>{const z=sel.value==='gt'?p[i]>50:p[i]>=50,ok=v===+z, id='S'+String(i+1).padStart(2,'0');if(!ok)misses++;
   return '<div class="cell '+(ok?'':'miss')+'" title="'+id+' · observed '+v+', predicted '+(+z)+'">'+id+'<b>'+(ok?'T':'F')+(z?'P':'N')+'</b></div>'}).join('');
  $('p',e).textContent=misses+' of 12 incorrect ('+Number((100*misses/12).toFixed(1))+'%). Only S04 is on the boundary.';
 };sel.onchange();
}
function explore(e,kind){
 const fraud=kind==='fraud',retail=kind==='retail';
 const title=fraud?'Which queue costs less?':retail?'Which forecast costs less?':'How many accounts are over the limit?';
 const label=fraud?'Cost per miss':retail?'Cost per shortage unit':'Probability limit';
 const max=fraud?160:retail?10:100,initial=fraud?60:retail?4:20;
 e.innerHTML='<div class="exercise"><h3>'+title+'</h3><div class="slab" style="margin-top:17px"><label for="slider">'+label+'</label><output></output></div><input type="range" id="slider" min="0" max="'+max+'" value="'+initial+'"><div class="bars" aria-live="polite"></div></div>';
 const input=$('input',e);
 input.oninput=()=>{
  const k=+input.value;let values=[];
  if(fraud)values=[[10,6],[20,4],[50,3]].map(([n,fn])=>[n+' reviews',3*n+k*fn]);
  else if(retail)values=[['Steady',4+27*k],['Promotion',20+20*k]];
  else{
   const a=[1,2,4,6,8,12,18,25,35,55];
   values=[['Original',a.filter(x=>x>k).length],['Challenger',a.filter(x=>x*100>k*k).length]];
  }
  $('output',e).textContent=k+(fraud||retail?'':'%');const top=fraud||retail?Math.max(...values.map(v=>v[1])):10;
  $('.bars',e).innerHTML=values.map(([label,n],i)=>'<span>'+label+'</span><div class="bar '+(i===1?'alt':'')+'" style="width:'+100*n/top+'%"></div><b>'+n+'</b>').join('');
 };input.oninput();
}
function mount(){
 toggleMenu(false);
 const active=page=== 'articles/start.html'?page:page.startsWith('articles/')?'articles/index.html':page.startsWith('reference/')?'reference/index.html':'';
 $$('a',nav).forEach(a=>{if(a.getAttribute('href')===root+active)a.setAttribute('aria-current','page');else a.removeAttribute('aria-current')});
 $$('.demo',view).forEach(e=>{const kind=e.dataset.demo;if(kind==='roc')roc(e);else if(kind==='trial')trial(e);else if(kind==='routing')routing(e);else explore(e,kind)});
 window.MMLab.start(view);
 initCopy();
 if(observer)observer.disconnect();
 if('IntersectionObserver' in window){
  observer=new IntersectionObserver(items=>{for(const item of items)if(item.isIntersecting)$$('.toc a',view).forEach(a=>a.classList.toggle('current',a.getAttribute('href')==='#'+item.target.id))},{rootMargin:'-15% 0px -62%'});
  $$('h2[id]',view).forEach(h=>observer.observe(h))
 }
}
// The standalone preview uses #page:section links. Normal site pages use relative URLs.
function renderHash(){
 const [path,id]=location.hash.slice(1).split(':');
 const next=path||currentPath;
 const section=$$('template[data-page]').find(t=>t.dataset.page===next);
 if(!section)return;
 if(next!==page||!view.dataset.ready){
  view.replaceChildren(section.content.cloneNode(true));page=next;view.dataset.ready='true';
  document.title=page==='index.html'?'ModelMetrics · Model evaluation in R':allPages.find(v=>v[0]===page)[1]+' · ModelMetrics';mount();
  $('#content').focus({preventScroll:true});
 }
 if(id){document.getElementById(id)?.scrollIntoView()}else window.scrollTo(0,0);
}
document.addEventListener('click',event=>{
 const link=event.target.closest('a');
 if(!link)return;
 if(dialog.open)dialog.close();
 if(!single)return;
 const href=link.getAttribute('href');if(!href||/^(https?:|mailto:)/.test(href))return;
 event.preventDefault();
 const dest=href.startsWith('#')?page+':'+href.slice(1):href.replace('#',':');
 if(location.hash==='#'+dest)renderHash();else location.hash=dest;
});
if(single){window.addEventListener('hashchange',renderHash);renderHash()}else mount();
function routing(e){
 const cls=['Billing','Delivery','Returns'],labels=[0,2,1,1,0,2];
 const x=[[.70,.20,.10],[.10,.55,.35],[.20,.70,.10],[.40,.50,.10],[.45,.50,.05],[.25,.30,.45]];
 e.innerHTML='<div class="exercise"><div class="slab"><h3>Check the class mapping</h3><label>Match by <select><option value="1">Name (development)</option><option value="0">Position (legacy)</option></select></label></div><p class="mapping"></p><div class="bars"></div><p class="logscore" aria-live="polite"></p></div>';
 const selector=$('select',e);
 selector.onchange=()=>{
  const order=+selector.value?[0,1,2]:[1,0,2];
  const probs=x.map((row,i)=>row[order[labels[i]]]);
  $('.mapping',e).textContent='Incoming columns · Delivery, Billing, Returns';
  $('.bars',e).innerHTML=probs.map((p,i)=>'<span>Ticket '+(i+1)+'</span><div class="bar '+(order[labels[i]]===labels[i]?'':'alt')+'" style="width:'+100*p+'%"></div><b>'+p.toFixed(2)+'</b>').join('');
  const loss=-probs.reduce((s,p)=>s+Math.log(p),0)/x.length;
  $('.logscore',e).textContent='Mean log loss is '+loss.toFixed(3)+'. '+(+selector.value?'Each bar shows the probability given to the correct class.':'Four rows use a probability from the wrong column.');
 };selector.onchange();
}
