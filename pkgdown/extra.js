/* ModelMetrics reference experiments. Pure calculation functions are also
 * loaded by Node for parity checks. Inputs never leave the current page. */
(function (host) {
  "use strict";
  const titles = {
    auc: "ROC AUC", gini: "Gini", brier: "Brier score",
    logLoss: "Binary log loss", confusionMatrix: "Correct decisions",
    ce: "Classification error", ppv: "Precision", recall: "Recall",
    tnr: "Specificity", npv: "Negative predictive value", f1Score: "F1 score",
    fScore: "F-beta score", mcc: "Matthews correlation", kappa: "Cohen’s kappa",
    mauc: "Macro AUC", mlogLoss: "Multiclass log loss", mae: "MAE", mse: "MSE",
    rmse: "RMSE", msle: "MSLE", rmsle: "RMSLE"
  };
  const aliases = { ppv: ["precision"], recall: ["sensitivity","tpr"], tnr: ["specificity"] };
  const names = Object.keys(titles);
  const classification = k => ["confusionMatrix","ce","ppv","npv","recall","tnr","f1Score","fScore","mcc","kappa"].includes(k);
  const logMetric = k => ["msle","rmsle"].includes(k);
  const family = k => ["mauc","mlogLoss"].includes(k) ? "multi" :
    ["mae","mse","rmse","msle","rmsle"].includes(k) ? "numeric" : "binary";
  const letters = ["A","B","C"];
  // Binary and multiclass probabilities use integer hundredths throughout.
  const scenarios = {
    binary: [
      ["Starting data", [0,0,1,0,0,1,0,0,1,1], [5,10,22,28,34,43,57,67,82,94], 60, 5],
      ["Trial endpoint", [1,0,1,1,0,0,1,0,0,1,0,1], [92,64,81,50,28,48,70,10,23,68,36,44], 50, 3],
      ["Rare events", [0,0,0,1,0,0,0,0,0,0,1,0,0,0,0,0], [2,8,5,24,3,9,51,37,8,6,90,5,20,1,4,12], 50, 3],
      ["Perfect ranking", [0,0,0,1,1,1], [8,12,18,26,33,41], 50, 3],
      ["Reversed ranking", [0,0,0,1,1,1], [92,80,70,32,24,1], 50, 5],
      ["Tied scores", [0,1,0,1,0,1], [20,20,50,50,80,80], 50, 3],
      ["Confident mistake", [1,0,1,0,1,0], [92,6,1,10,83,12], 50, 2]
    ],
    numeric: [
      ["Starting data", [0,5,20], [1,7,15], 0, 2],
      ["Promotion week", [30,40,28,35,42,31,38,96], [31,39,29,34,43,30,39,72], 0, 7],
      ["One large miss", [5,10,15,20,25,30], [5,10,15,20,25,75], 0, 5],
      ["Same absolute miss", [0,2,8,16,32,80], [4,6,12,20,36,84], 0, 0],
      ["Perfect fit", [5,12,27,19,23], [5,12,27,19,23], 0, 2]
    ],
    multi: [
      ["Starting data", [0,1,2,1], [[80,10,10],[40,30,30],[10,20,70],[20,60,20]],0,1],
      ["Ticket routing", [0,2,1,1,0,2], [[70,20,10],[10,55,35],[20,70,10],[40,50,10],[45,50,5],[25,30,45]],0,1],
      ["Class C absent", [0,1,0,1], [[80,10,10],[10,70,20],[60,20,20],[30,50,20]],0,1],
      ["Tied scores", [0,1,2,0,1,2], Array.from({length:6},()=>[34,33,33]),0,2],
      ["Confident mistake", [0,1,2,0,1,2], [[95,3,2],[95,1,4],[4,3,93],[90,7,3],[2,93,5],[3,2,95]],0,1]
    ]
  };
  function example(k, n=0) {
    const [label,y,p,cut,row]=scenarios[family(k)][n];
    return { y:y.slice(),p:p.map(v=>Array.isArray(v)?v.slice():v),cut,row,beta:2,n };
  }
  const mean = x => x.reduce((s,v)=>s+v,0)/x.length;
  const clip = v => Math.min(1-1e-15,Math.max(1e-15,v/100));
  const fmt = (v,n=3) => !Number.isFinite(v) ? "Undefined" : (Math.abs(v)<1e-12?0:v).toFixed(n);
  const prob = v => (v/100).toFixed(2);
  const human = v => Math.abs(v)>=10000 ? v.toLocaleString("en-US",{maximumFractionDigits:1}) : String(+v.toFixed(3));
  function pairs(y,p) {
    let wins=0,ties=0,count=0;
    y.forEach((v,i)=>{if(v===1)y.forEach((u,j)=>{
      if(u===0){count++;wins+=+(p[i]>p[j]);ties+=+(p[i]===p[j])}
    })});
    return {wins,ties,count,value:(wins+.5*ties)/count};
  }
  function counts(s) {
    let tp=0,fp=0,tn=0,fn=0;
    s.p.forEach((p,i)=>{
      const z=p>s.cut;
      if(z){if(s.y[i])tp++;else fp++}
      else if(s.y[i])fn++;else tn++;
    });
    return {tp,fp,tn,fn};
  }
  function decision(k,s){
    const cm=counts(s),{tp,fp,tn,fn}=cm,n=s.y.length,b=s.beta**2;
    const observed=(tp+tn)/n, expected=((tp+fp)*(tp+fn)+(tn+fn)*(tn+fp))/(n*n);
    const denom=Math.sqrt((tp+fp)*(tp+fn)*(tn+fp)*(tn+fn));
    const f=t=>(1+t)*tp/((1+t)*tp+t*fn+fp);
    const values={confusionMatrix:observed,ce:(fp+fn)/n,ppv:tp/(tp+fp),npv:tn/(tn+fn),
      recall:tp/(tp+fn),tnr:tn/(tn+fp),f1Score:f(1),fScore:f(b),mcc:(tp*tn-fp*fn)/denom,
      kappa:(observed-expected)/(1-expected)};
    const value=values[k];
    return {value,cm,observed,expected};
  }
  function calculate(k,s) {
    const {p,y}=s;
    if(classification(k))return decision(k,s);
    if(k==="auc"||k==="gini"){
      const stats=pairs(y,p);
      const order=p.map((_,i)=>i).sort((a,b)=>p[b]-p[a]||a-b);
      const total=y.reduce((a,b)=>a+b,0);
      let seen=0;const path=[[0,0]], gain=[[0,0]];
      let neg=0;
      for(let j=0;j<order.length;j++){
        const i=order[j];
        if(y[i])seen++;else neg++;
        if(p[i]!==p[order[j+1]]){
          path.push([neg/(y.length-total),seen/total]);
          gain.push([(j+1)/y.length,seen/total]);
        }
      }
      const value=k==="auc"?stats.value:2*stats.value-1;
      return {value,stats,path,gain};
    }
    if(k==="mauc"){
      const parts=letters.map((_,j)=>pairs(y.map(v=>+(v===j)),p.map(row=>row[j])).value);
      return {parts,value:mean(parts)};
    }
    let losses;
    if(k==="mlogLoss")losses=y.map((v,i)=>-Math.log(clip(p[i][v])));
    else if(k==="logLoss")losses=y.map((v,i)=>v?-Math.log(clip(p[i])):-Math.log1p(-clip(p[i])));
    else if(k==="brier")losses=y.map((v,i)=>(v-p[i]/100)**2);
    else{
      const log=logMetric(k);
      losses=y.map((v,i)=>{
        const d=log?Math.log(1+v)-Math.log(1+p[i]):v-p[i];
        return k==="mae"?Math.abs(d):d*d;
      });
    }
    const value=["rmse","rmsle"].includes(k)?Math.sqrt(mean(losses)):mean(losses);
    return {losses,value};
  }
  // Fixed-point redistribution leaves a valid matrix even at the simplex corners.
  function rebalance(row,j,newValue){
    const other=[0,1,2].filter(i=>i!==j),[a,b]=other;
    const share=row[a]+row[b]===0 ? 0.5 : row[a]/(row[a]+row[b]);
    const u=row.slice();u[j]=newValue;u[a]=Math.round((100-newValue)*share);u[b]=100-newValue-u[a];
    return u;
  }
  function rCode(k,s,fn=k,other=""){
    const c=v=>"c("+v.join(", ")+")";
    let out=[];
    if(family(k)==="multi"){
      out.push('classes <- c("A", "B", "C")',
        "y <- factor("+c(s.y.map(v=>'"'+letters[v]+'"'))+", levels = classes)",
        "p <- rbind(\n  "+s.p.map(row=>c(row.map(prob))).join(",\n  ")+"\n)",
        "colnames(p) <- classes");
    }else{
      out.push("y <- "+c(s.y),"p <- "+c(family(k)==="numeric"?s.p:s.p.map(prob)));
    }
    function call(key,name){
      let args="y, p";
      if(key==="ce")args+=', type = "probability", cutoff = '+prob(s.cut);
      else if(classification(key))args+=", cutoff = "+prob(s.cut)+(key==="fScore"?", beta = "+s.beta:"");
      let line="ModelMetrics::"+name+"("+args+")";
      if(key==="auc"||key==="gini")line="if (length(unique(y)) == 2) "+line+" else NA_real_";
      if(logMetric(key))line="if (all(y >= 0) && all(p >= 0)) "+line+" else NA_real_";
      return line;
    }
    if(k==="auc")out.push("cutoff <- "+prob(s.cut),"ModelMetrics::confusionMatrix(y, p, cutoff = cutoff)");
    out.push(call(k,fn));
    if(other)out.push(call(other,other));
    return out.join("\n");
  }
  // M3 first-horizon sMAPE. Keep small differences visible when naming a winner.
  function forecastComparison(actual, forecasts){
    const errors=forecasts.map(f=>200*Math.abs(actual-f)/(actual+f));
    const [a,b]=errors;
    let digits=2;
    while(digits<12 && ((a!==b && a.toFixed(digits)===b.toFixed(digits)) ||
          errors.some(e=>e>0 && Number(e.toFixed(digits))===0))) digits++;
    return {errors,labels:errors.map(e=>e.toFixed(digits)+"%"),
            winner:a===b?"Tie":a<b?"Naive2":"Theta"};
  }
  // Every result of the probability demo. Probabilities and the cutoff are in hundredths.
  function whatIf(y,p,cut){
    const s={y,p,cut,beta:1},value=k=>calculate(k,s).value;
    return {auc:value("auc"),brier:value("brier"),logLoss:value("logLoss"),recall:value("recall"),
      precision:value("ppv"),...counts(s),pairs:pairs(y,p)};
  }
  // A row fits if it has the chosen value for each filter that is set.
  const fits=(row,chosen)=>Object.entries(chosen).every(([k,v])=>!v||row[k].split(" ").includes(v));
  const api={titles,aliases,names,family,classification,scenarios,example,calculate,rebalance,rCode,forecastComparison,whatIf,fits};
  if(typeof module!=="undefined"&&module.exports){module.exports=api;return}
  const ink="var(--lab-accent)",orange="var(--lab-dot)",muted="var(--lab-line)";
  function graph(label,body){
    return '<svg viewBox="0 0 404 250" role="img" aria-label="'+label+'">'+body+'</svg>';
  }
  function text(x,y,value,anchor="middle",style=""){
    return '<text x="'+x+'" y="'+y+'" text-anchor="'+anchor+'" class="'+style+'">'+value+'</text>';
  }
  function line(x,y,x1,y1,color=muted,dash="",w=1){
    return '<path d="M'+x+' '+y+'L'+x1+' '+y1+'" fill="none" stroke="'+color+'" stroke-width="'+w+'" stroke-dasharray="'+dash+'"/>';
  }
  function point(x,y,color=orange,r=6){
    return '<circle cx="'+x+'" cy="'+y+'" r="'+r+'" fill="'+color+'" stroke="var(--lab-bg)" stroke-width="2.4"/>';
  }
  function path(points,color=ink,width=3,fill="none"){
    return '<path d="M'+points.map(a=>a.join(' ')).join('L')+'" fill="'+fill+'" stroke="'+color+'" stroke-linecap="round" stroke-linejoin="round" stroke-width="'+width+'"/>';
  }
  function axes(top=1,low=0,xlabel="Cutoff",ylabel="Score",keys=null) {
    const X=v=>47+340*v,Y=v=>204-180*(v-low)/(top-low);
    let g=text(47,14,ylabel,"start","lab-axis")+text(217,246,xlabel,"middle","lab-axis");
    for(let j=0;j<=4;j++){
      const frac=j/4, a=low+(top-low)*frac;
      g+=line(47,Y(a),387,Y(a),Math.abs(a)<1e-10?"var(--lab-tick)":muted);
      g+=text(38,Y(a)+4,Math.abs(a)>999?human(a/1000)+"k":human(a),"end");
      if(!keys)g+=text(X(frac),224,human(frac))+line(X(frac),24,X(frac),204);
    }
    if(keys)keys.forEach((v,i)=>{
      if(keys.length<=12||i%2===0)g+=text(X((i+.5)/keys.length),224,v);
    });
    const mark=(a,b)=>line(X(a),Y(b),X(a),204,orange,"4 4",1.6)+line(47,Y(b),X(a),Y(b),orange,"4 4",1.6)+point(X(a),Y(b));
    return {g,X,Y,mark};
  }
  function rankChart(k,s,r){
    if(!r.stats.count)return blank("Include an event and a non-event to compare pairs.");
    const auc=k==="auc";
    let {g,X,Y,mark}=axes(1,0,auc?"False positive rate":"Share of rows, highest score first",auc?"True positive rate":"Share of events captured");
    const curve=(auc?r.path:r.gain).map(([x,y])=>[X(x),Y(y)]);
    const base=[[X(1),Y(1)],[X(0),Y(0)]];
    g+=path([...curve,...(auc?[[X(1),Y(0)]]:base)],"none",0,"var(--lab-tint)");
    g+=line(X(0),Y(0),X(1),Y(1),"var(--lab-tick)","5 5",1.5);
    if(!auc)g+=path([[X(0),Y(0)],[X(mean(s.y)),Y(1)],[X(1),Y(1)]],"var(--lab-tick)",1.5).replace('fill="none"','fill="none" stroke-dasharray="3 3"');
    g+=path(curve);
    if(auc){
      const {tp,fn,fp,tn}=counts(s);
      g+=mark(fp/(fp+tn),tp/(tp+fn));
    }else{
      const rank=new Set(s.p.filter(v=>v>=s.p[s.row])).size;
      g+=point(...curve[rank]);
    }
    return graph(auc?"ROC curve with the selected operating point":"Cumulative gains against random and ideal order",g);
  }
  function confusion(s,r){
    const {tn,fn,fp,tp}=r.cm;
    let g=text(200,18,"Actual 0")+text(324,18,"Actual 1")+text(123,79,"Predicted 0","end")+text(123,175,"Predicted 1","end");
    [tn,fn,fp,tp].forEach((v,i)=>{
      const x=142+124*(i%2),y=30+96*Math.floor(i/2),isError=i===1||i===2;
      const color=isError?orange:ink;
      g+='<rect x="'+x+'" y="'+y+'" width="116" height="88" rx="6" fill="'+color+'" fill-opacity="'+(.08+.35*v/s.y.length)+'"/>';
      g+=text(x+58,y+44,v,"middle","lab-cell")+text(x+58,y+67,["True neg.","False neg.","False pos.","True pos."][i]);
    });
    return graph("Predicted rows by actual columns. TN "+tn+", FN "+fn+", FP "+fp+", TP "+tp,g);
  }
  const blank=t=>'<div class="lab-blank">'+t+'</div>';
  function cutChart(k,s,r){
    const low=["kappa","mcc"].includes(k)?-1:0;
    let {g,X,Y,mark}=axes(1,low,"Cutoff",titles[k]);
    const edges=[...new Set([0,...s.p,100])].sort((a,b)=>a-b);
    let prev,any=false;
    for(let i=1;i<edges.length;i++){
      const a=edges[i-1],b=edges[i];
      const val=decision(k,{...s,cut:(a+b)/2}).value;
      if(Number.isFinite(val)){
        any=true;
        const x=X(a/100),xx=X(b/100),y=Y(val);
        if(Number.isFinite(prev))g+=line(x,Y(prev),x,y,ink,"",2.8);
        g+=line(x,y,xx,y,ink,"",3.2);
        if(!low)g+='<rect x="'+x+'" y="'+y+'" width="'+(xx-x)+'" height="'+(204-y)+'" fill="var(--lab-tint)"/>';
      }
      prev=val;
    }
    for(const cut of [0,100]){
      const v=decision(k,{...s,cut}).value;
      if(Number.isFinite(v)){any=true;g+=point(X(cut/100),Y(v),ink,3.5)}
    }
    if(!any)return blank("No defined value for these labels and scores. Edit the rows below.");
    g+=Number.isFinite(r.value)?mark(s.cut/100,r.value):line(X(s.cut/100),24,X(s.cut/100),204,orange,"4 4",2);
    return graph(titles[k]+" by cutoff. Gaps indicate undefined rates.",g);
  }
  function probChart(k,s,r){
    const i=s.row,v=s.y[i],brier=k==="brier",loss=(p,y)=>brier?(p-y)**2:(y?-Math.log(p):-Math.log1p(-p));
    const top=brier?1:Math.max(5,Math.ceil(r.losses[i]));
    let {g,X,Y,mark}=axes(top,0,"Predicted probability","Loss for one observation");
    for(const y of [1-v,v]){
      const pts=Array.from({length:101},(_,j)=>[X(j/100),Y(Math.min(top,loss(clip(j),y)))]);
      if(!brier){
        const edge=y?0:100;
        pts[edge]=[X(y?Math.exp(-top):1-Math.exp(-top)),Y(Math.min(top,loss(clip(edge),y)))];
      }
      g+=path(pts,y===v?ink:"var(--lab-tick)",v===y?3:1.6).replace('fill="none"','fill="none" stroke-dasharray="'+(v===y?'none':'5 4')+'"');
    }
    g+=mark(s.p[i]/100,r.losses[i]);
    return graph("Row "+(i+1)+" loss for the observed class, with the other class dashed",g);
  }
  function numericChart(k,s,r){
    const log=logMetric(k);
    const scale=v=>log?Math.log(1+v):v;
    const mx=Math.max(...s.y,...s.p);
    const top=log?Math.max(1,Math.ceil(scale(mx))):Math.max(4,4*Math.ceil(mx/4));
    const low=log?0:Math.min(0,4*Math.floor(Math.min(...s.y,...s.p)/4));
    let {g,X,Y}=axes(top,low,"Observation",log?"log(1 + value)":"Value",s.y.map((_,i)=>i+1));
    const radius=s.y.length>12?4.3:6;
    s.y.forEach((y,i)=>{
      const x=X((i+.5)/s.y.length),a=Y(scale(y)),b=Y(scale(s.p[i]));
      if(i===s.row){
        const w=Math.min(48,316/s.y.length);
        g+='<rect x="'+(x-w/2)+'" y="19" width="'+w+'" height="191" rx="5" fill="var(--lab-tint)"/>';
      }
      g+=line(x,a,x,b,"var(--lab-tick)","",2.4);
      g+=point(x,a,ink,radius+1)+point(x,b,orange,a===b?radius*.58:radius);
    });
    return graph("Observed values and forecasts with a line for each residual",g);
  }
  function multiChart(k,s,r){
    const a=k==="mauc",values=a?r.parts:r.losses;
    const top=a?1:Math.max(1,Math.ceil(Math.max(...values)));
    let {g,X,Y}=axes(top,0,a?"Class":"Observation",a?"One-vs-rest AUC":"Log loss by row",a?letters:values.map((_,i)=>i+1));
    const step=340/values.length,w=Math.min(58,step*.63);
    values.forEach((v,i)=>{
      const x=X((i+.5)/values.length),color=(a?s.y[s.row]:s.row)===i?orange:ink;
      if(!Number.isFinite(v)){g+=text(x,Y(.5),"N/A");return}
      g+='<rect x="'+(x-w/2)+'" y="'+Y(v)+'" width="'+w+'" height="'+(204-Y(v))+'" fill="'+color+'" rx="3"/>';
      if(values.length<=6)g+=text(x,v/top>.22?Y(v)+21:Y(v)-7,fmt(v,2),"middle",v/top>.22?(color===ink?"lab-inverse":"lab-warm"):"lab-axis");
    });
    return graph(a?"AUC for each class":"Log loss for each observation",g);
  }
  function explain(k,s,r){
    const i=s.row,n=s.y.length;
    if(classification(k)){
      const {tp,fp,tn,fn}=r.cm;
      const equal=s.p.filter(p=>p===s.cut).length;
      const boundary=equal?" "+equal+(equal===1?" score equals":" scores equal")+" the cutoff and "+(equal===1?"counts":"count")+" as negative.":"";
      if(!Number.isFinite(r.value))return ({
        ppv:"No rows are flagged.",
        npv:"Every row is flagged.",
        recall:"There are no actual positives.",
        mcc:"MCC needs variation in both outcomes and decisions. A constant vector makes its denominator zero.",
        kappa:"Expected agreement is 1, leaving a zero denominator.",
        tnr:"There are no actual negatives. Specificity has a zero denominator."
      }[k]||"There are no actual or predicted positives.")+" R returns NA with a warning.";
      const msg={
        ppv:tp+" of "+(tp+fp)+" positive decisions are true positives.",
        npv:tn+" of "+(tn+fn)+" negative decisions are true negatives.",
        recall:tp+" of "+(tp+fn)+" observed events are detected. "+fn+" missed.",
        tnr:tn+" of "+(tn+fp)+" non-events are correctly cleared.",
        f1Score:"The numerator is twice the true positives ("+(2*tp)+"). The denominator adds "+(fp+fn)+" errors.",
        fScore:"Each missed event has "+human(s.beta*s.beta)+" times the weight of a false alarm in the denominator.",
        mcc:"The numerator is ("+tp+" × "+tn+") − ("+fp+" × "+fn+") = "+(tp*tn-fp*fn)+".",
        kappa:"Observed agreement is "+fmt(r.observed)+". Expected agreement is "+fmt(r.expected)+".",
        ce:(fp+fn)+" of "+n+" decisions are wrong. Labels are compared after applying the cutoff.",
        confusionMatrix:tp+tn+" of "+n+" are correct. The matrix shows predicted rows and actual columns."
      };
      return msg[k]+boundary;
    }
    if(k==="auc"||k==="gini"){
      const {wins,ties,count,value}=r.stats;
      if(!count)return "The R example returns NA until both outcomes are present.";
      if(k==="auc")return wins+" wins and "+ties+(ties===1?" tie":" ties")+" in "+count+" pairs. Change a score to reorder pairs. Moving only the cutoff leaves AUC fixed.";
      if(ties)return "Tied scores enter the curve together. Each tied pair contributes zero to Gini.";
      return "The dashed upper line shows perfect ordering. Gini equals 2 × "+fmt(value)+" − 1, up to rounding.";
    }
    if(k==="mauc")return Number.isFinite(r.value)?"Each class contributes one third. Moving probabilities changes AUC only when it changes order or ties.":"Undefined AUC for "+letters.filter((_,j)=>!Number.isFinite(r.parts[j])).join(", ")+". R warns and returns NA for the macro average. Other defined areas are preserved.";
    if(k==="mlogLoss")return "Row "+(i+1)+" assigns "+prob(s.p[i][s.y[i]])+" to class "+letters[s.y[i]]+" and contributes "+fmt(r.losses[i])+" before averaging. The other two probabilities adjust automatically.";
    if(family(k)==="numeric"){
      const sum=r.losses.reduce((a,b)=>a+b,0);
      const units=k==="mae"?"absolute error":logMetric(k)?"squared log error":"squared error";
      return sum===0?"All forecasts match their observations. Try moving a forecast away from its observed value.":"Row "+(i+1)+" accounts for "+fmt(100*r.losses[i]/sum,1)+"% of total "+units+"."+(k.startsWith("r")?" The square root is taken after averaging.":"");
    }
    return "Row "+(i+1)+" contributes "+fmt(r.losses[i])+" before averaging. The dashed line shows the opposite outcome."+(k==="logLoss"&&s.p.some(v=>v===0||v===100)?" R clips extreme probabilities at 1e-15 and 1 − 1e-15.":"");
  }
  const icons={
    reset:"M3 11a9 9 0 1 1 2 7M3 4v7h7",
    table:"M3 4h18v16H3zM3 10h18M3 15h18M10 4v16",
    code:"M7 6l-6 6 6 6M17 6l6 6-6 6M14 3l-4 18",
    bars:"M4 6h4m4 0h8M4 18h10m4 0h2M10 4a2 2 0 1 0 .1 0M16 16a2 2 0 1 0 .1 0",
    chart:"M3 3v18h18M6 17v-5h5V8h5V4h5",
    small:"M4 12h16",add:"M4 12h16M12 4v16",copy:"M8 8h12v13H8zM15 5V3H4v13h1"
  };
  const icon=k=>'<svg width="17" height="17" viewBox="0 0 24 24" aria-hidden="true" stroke="currentColor" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round" fill="none"><path d="'+icons[k]+'"/></svg>';
  const option=(id,label,selected=false)=>'<option value="'+id+'"'+(selected?" selected":"")+'>'+label+'</option>';
  const button=(act,label,ic)=>'<button type="button" data-action="'+act+'">'+(ic?icon(ic):"")+label+'</button>';
  function range(key,label,min,max,step,v){
    return '<label class="lab-control"><span>'+label+'<output data-val="'+key+'"></output></span>'+
      '<input type="range" data-sl="'+key+'" min="'+min+'" max="'+max+'" step="'+step+'" value="'+v+'"></label>';
  }
  function mount(el,k) {
    if(!names.includes(k)||el.dataset.ready)return;
    el.dataset.ready="1";
    const $=sel=>el.querySelector(sel),$$=sel=>Array.from(el.querySelectorAll(sel));
    const type=family(k),multi=type==="multi",num=type==="numeric",cls=classification(k);
    let s=example(k), other="", fn=k, matrix=k==="confusionMatrix";
    const presets=scenarios[type].map((v,j)=>option(j,v[0])).join("");
    const peers=names.filter(v=>family(v)===type&&k!==v&&v!=="confusionMatrix"&&
      (cls||!classification(v))).map(v=>option(v,titles[v])).join("");
    el.innerHTML='<div class="lab-heading"><h2 id="try-it">'+icon("bars")+'Try it</h2>'+
      '<div class="lab-scenarios"><select aria-label="Example data" data-set>'+presets+'</select>'+
      button("reset","Reset","reset")+'</div></div>'+
      '<div class="lab-grid"><div class="lab-plot"></div><div class="lab-settings">'+
      '<div class="lab-score"><span>'+titles[k]+'</span><strong aria-live="polite" data-result></strong></div>'+
      '<div class="lab-controls"></div></div></div>'+
      '<div class="lab-stats"></div><p class="lab-note" aria-live="polite"></p>'+
      '<div class="lab-actions">'+button("input","Edit data","table")+button("code","R code","code")+
      '<select data-compare aria-label="Compare on these rows">'+option("","Compare with…")+peers+'</select></div>'+
      '<div class="lab-compare" hidden></div>'+
      '<div class="lab-editor" id="lab-input" hidden></div>'+
      '<div class="lab-code" id="lab-code" hidden><div class="lab-rhead">'+
      (aliases[k]?'<label>Function <select aria-label="R function name" data-alias>'+[k,...aliases[k]].map(v=>option(v,v+"()")).join("")+'</select></label>':'<b>Reproduce in R</b>')+
      button("copy","Copy","copy")+'</div><pre class="console"><code></code></pre><p class="lab-return"></p></div>';
    const rows=$(".lab-editor"), controls=$(".lab-controls"),graphArea=$(".lab-plot");
    function sliders(){
      const i=s.row;
      let html="";
      if(cls||k==="auc"){
        html+=range("cut","Cutoff",0,100,1,s.cut);
        if(k==="fScore")html+=range("beta","Beta",.25,4,.25,s.beta);
        if(cls)html+='<div class="lab-rule">Positive if score &gt; cutoff</div>';
      }
      if(!cls){
        const rowOpts=s.y.map((v,j)=>option(j,"Row "+(j+1)+" · "+(num?"actual "+v:multi?"class "+letters[v]:v?"event":"non-event"),i===j)).join("");
        html+='<select aria-label="Selected observation" data-row>'+rowOpts+'</select>';
        if(multi)html+=letters.map((ch,j)=>range("p"+j,"P("+ch+")",0,100,1,s.p[i][j])).join("");
        else if(num)html+=range("p","Forecast",logMetric(k)?0:Math.max(-1000,Math.min(0,Math.floor(Math.min(...s.y,...s.p)*1.5))),Math.min(1000,Math.max(10,Math.ceil(Math.max(...s.y,...s.p)*1.5))),.1,s.p[i]);
        else html+=range("p",k==="auc"||k==="gini"?"Score":"Probability",0,100,1,s.p[i]);
      }
      if(cls&&k!=="confusionMatrix")html+=button("matrix",matrix?"Show curve":"Show counts",matrix?"chart":"table");
      controls.innerHTML=html;
    }
    const output=(r,key)=>{
      if(key==="confusionMatrix")return (r.cm.tp+r.cm.tn)+" / "+s.y.length;
      if(!Number.isFinite(r.value))return "Undefined";
      return Math.abs(r.value)>=1000?human(r.value):fmt(r.value);
    };
    function cell(key,v){return '<div><span>'+key+'</span><b>'+v+'</b></div>'}
    function stats(r){
      if(cls){
        const {tp,tn,fp,fn}=r.cm;
        return cell("True positive",tp)+cell("False positive",fp)+cell("True negative",tn)+cell("False negative",fn);
      }
      if(k==="auc"){
        const c=counts(s);
        return cell("True positive",c.tp+" / "+(c.tp+c.fn))+cell("False positive",c.fp+" / "+(c.fp+c.tn));
      }
      if(k==="gini")return cell("ROC AUC",fmt(r.stats.value))+cell("Tied pairs",r.stats.ties);
      if(k==="mauc")return letters.map((a,i)=>cell("Class "+a,fmt(r.parts[i]))).join("");
      if(num)return cell('<i></i>Actual',s.y[s.row])+cell('<i class="warm"></i>Forecast',s.p[s.row])+cell("Residual",human(s.y[s.row]-s.p[s.row]));
      return cell("Row loss",fmt(r.losses[s.row]))+cell("Observations",s.y.length);
    }
    function update(){
      const i=s.row,r=calculate(k,s);
      const res=$("[data-result]");
      res.textContent=output(r,k);res.classList.toggle("long",res.textContent.length>7);
      res.dataset.value=Number.isFinite(r.value)?String(r.value):"NA";
      $$("[data-sl]").forEach(input=>{
        const key=input.dataset.sl;
        const v=key==="p"?s.p[i]:key.startsWith("p")?s.p[i][+key[1]]:s[key];
        const label=key==="beta"||num?String(v):prob(v);
        input.value=v;input.setAttribute("aria-valuetext",label);
        input.style.setProperty("--pct",100*(v-Number(input.min))/(Number(input.max)-Number(input.min))+"%");
        $('[data-val="'+key+'"]').textContent=label;
      });
      if(cls)graphArea.innerHTML=matrix?confusion(s,r):cutChart(k,s,r);
      else if(num)graphArea.innerHTML=numericChart(k,s,r);
      else if(multi)graphArea.innerHTML=multiChart(k,s,r);
      else if(k==="auc"||k==="gini")graphArea.innerHTML=rankChart(k,s,r);
      else graphArea.innerHTML=probChart(k,s,r);
      $(".lab-stats").innerHTML=stats(r);
      $(".lab-note").textContent=explain(k,s,r);
      const comparison=$(".lab-compare");
      comparison.hidden=!other;
      if(other){
        const invalidLog=logMetric(other)&&[...s.y,...s.p].some(v=>v<0);
        const next=invalidLog?{value:NaN}:calculate(other,s);
        comparison.innerHTML='<b>'+titles[other]+' &nbsp; '+output(next,other)+'</b> · Same '+s.y.length+' rows'+
          (classification(other)?', score &gt; '+prob(s.cut)+(other==="fScore"?", beta "+s.beta:""):"")+
          (invalidLog?" · Use nonnegative values for this log comparison.":"");
      }
      $(".lab-code code").textContent=rCode(k,s,fn,other);
      $(".lab-return").textContent=k==="confusionMatrix"?"Predicted rows, actual columns. The count above sums the main diagonal.":Number.isFinite(r.value)?"Result for "+fn+"() ≈ "+fmt(r.value,6):"The displayed example has no defined value.";
      if(!rows.hidden)syncRows();
    }
    function changeRow(j){s.row=j;sliders();update()}
    function control(input){
      const key=input.dataset.sl,v=Number(input.value);
      if(key==="p")s.p[s.row]=v;
      else if(key.startsWith("p")){
        const j=+key[1];
        if(!input._basis)input._basis=s.p[s.row].slice();
        s.p[s.row]=rebalance(input._basis,j,v);
      }else s[key]=v;
      update();
    }
    function edit(){
      const min=num&&!logMetric(k)?-1000:0;
      const number=(i,field,label)=>'<input type="number" aria-label="Row '+(i+1)+' '+label+'" min="'+min+'" max="'+(num?1000:1)+'" step="'+(num ? 0.1 : 0.01)+'" data-i="'+i+'" data-field="'+field+'" required>';
      const n=s.y.length;
      rows.innerHTML='<p>'+(multi?"Set any probability. The other two adjust to keep the row total at 1.":num?"Edit actuals and forecasts in tenths, from "+min+" to 1,000.":"Change a label or enter a score from 0 to 1 in hundredths.")+'</p>'+
        '<div class="lab-table"><table><thead><tr><th>Row</th><th>Actual</th>'+
        (multi?letters.map(ch=>'<th>P('+ch+')</th>').join(""):'<th>'+(num?"Forecast":"Score")+'</th>')+
        '<th aria-label="Remove"></th></tr></thead><tbody>'+
        s.y.map((y,i)=>'<tr data-index="'+i+'"><td><button type="button" aria-label="Select row '+(i+1)+'" data-inspect="'+i+'">'+(i+1)+'</button></td><td>'+
          (num?number(i,"y","actual"):'<select data-i="'+i+'" data-field="y" aria-label="Row '+(i+1)+' actual">'+
            (multi?letters:[0,1]).map((a,j)=>option(j,a,y===j)).join("")+'</select>')+
          '</td>'+(multi?letters.map((ch,j)=>'<td>'+number(i,"p"+j,"P("+ch+")")+'</td>').join(""):'<td>'+number(i,"p",num?"forecast":"score")+'</td>')+
          '<td><button type="button" data-delete="'+i+'" aria-label="Remove row '+(i+1)+'" '+(n<=2?'disabled':'')+'>'+icon("small")+'</button></td></tr>').join("")+
        '</tbody></table></div><div class="lab-add">'+button("add","Add row","add")+'<span>'+n+' / 20 rows</span></div>'+
        '<p class="lab-error" role="alert"></p>';
      $('[data-action="add"]').disabled=n>=20;syncRows();
    }
    function syncRows(){
      $$("[data-field]").forEach(el=>{
        if(el===document.activeElement&&el.tagName==="INPUT")return;
        const i=+el.dataset.i,key=el.dataset.field;
        // Rebuilding a table can blur a cell after the last row was removed.
        if(i>=s.y.length)return;
        const v=key==="y"?s.y[i]:multi?s.p[i][+key[1]]:s.p[i];
        el.value=(num||key==="y")?String(v):prob(v);
      });
      $$("[data-index]").forEach(row=>row.classList.toggle("active",+row.dataset.index===s.row));
    }
    rows.addEventListener("input",e=>{
      const f=e.target;if(!f.dataset.field)return;
      const i=+f.dataset.i,key=f.dataset.field,v=+f.value;
      if(f.value===""||!f.validity.valid){
        $(".lab-error").textContent="Enter a value in the allowed range and step. The result keeps the last valid value.";return;
      }
      $(".lab-error").textContent="";
      if(key==="y")s.y[i]=v;
      else if(multi)s.p[i]=rebalance(s.p[i],+key[1],Math.round(100*v));
      else s.p[i]=num?v:Math.round(100*v);
      changeRow(i);
    });
    rows.addEventListener("focusout",e=>{
      if(e.target.dataset.field){$(".lab-error").textContent="";syncRows()}
    });
    controls.addEventListener("input",e=>{if(e.target.dataset.sl)control(e.target)});
    controls.addEventListener("change",e=>{
      if(e.target.hasAttribute("data-row")){changeRow(+e.target.value);$("[data-row]").focus({preventScroll:true})}
      else delete e.target._basis;
    });
    function refresh(){
      sliders();if(!rows.hidden)edit();update();
    }
    $("[data-set]").onchange=e=>{s=example(k,+e.target.value);refresh()};
    $("[data-compare]").onchange=e=>{other=e.target.value;update()};
    if($("[data-alias]"))$("[data-alias]").onchange=e=>{fn=e.target.value;update()};
    el.addEventListener("click",async e=>{
      const b=e.target.closest("button");if(!b)return;
      const act=b.dataset.action;
      if(act==="reset"){
        s=example(k);other="";fn=k;matrix=k==="confusionMatrix";
        $("[data-set]").value="0";$("[data-compare]").value="";
        if($("[data-alias]"))$("[data-alias]").value=k;
        refresh();
      }else if(act==="matrix"){
        matrix=!matrix;sliders();update();$('[data-action="matrix"]').focus({preventScroll:true});
      }else if(act==="input"||act==="code"){
        const panel=$("#lab-"+act);
        panel.hidden=!panel.hidden;b.setAttribute("aria-expanded",String(!panel.hidden));
        if(act==="input"&&!panel.hidden)edit();
      }else if(act==="add"&&s.y.length<20){
        s.y.push(multi?s.y.length%3:0);
        s.p.push(multi?[34,33,33]:num?0:50);s.row=s.y.length-1;refresh();
        const table=$(".lab-table");table.scrollTop=table.scrollHeight;
        $('tr[data-index="'+s.row+'"] [data-field="y"]').focus({preventScroll:true});
      }else if(b.dataset.delete!==undefined&&s.y.length>2){
        const j=+b.dataset.delete;s.y.splice(j,1);s.p.splice(j,1);
        s.row=Math.min(j,s.y.length-1);refresh();
        $('[data-inspect="'+s.row+'"]').focus({preventScroll:true});
      }else if(b.dataset.inspect!==undefined)changeRow(+b.dataset.inspect);
      else if(act==="copy"){
        const code=$(".lab-code code");
        try{await navigator.clipboard.writeText(code.textContent);b.textContent="Copied"}
        catch(err){const range=document.createRange();range.selectNodeContents(code);
          const selection=window.getSelection();selection.removeAllRanges();selection.addRange(range);b.textContent="Selected"}
        setTimeout(()=>{b.innerHTML=icon("copy")+"Copy"},1400);
      }
    });
    for(const name of ["input","code"]){
      const b=$('[data-action="'+name+'"]');b.setAttribute("aria-expanded","false");
      b.setAttribute("aria-controls","lab-"+name);
    }
    refresh();
  }
  // The article embeds observations and counts from the installed R datasets.
  // Each study uses the observations embedded by classic_view.R at knit time.
  function study(el, data){
    const kind=el.dataset.classic;
    const sum=xs=>xs.reduce((a,b)=>a+b,0);
    const pct=x=>(100*x).toFixed(1)+"%";
    const select=(title,labels,initial=0)=>`<label>${title}
      <select>${labels.map((s,i)=>`<option value="${i}" ${i===initial?"selected":""}>${s}</option>`).join("")}</select></label>`;
    const slider=(title,min,max,value)=>`<label>${title}
      <input type="range" min="${min}" max="${max}" value="${value}"></label>`;
    const button=label=>`<button type="button">${label}</button>`;
    function panel(controls,render){
      el.innerHTML=`<div class="classic-actions">${controls}</div>
        <div class="study-view"></div><div class="classic-summary" aria-live="polite"></div>`;
      const input=el.querySelector("select,input"), buttons=el.querySelectorAll("button");
      let lastValid=input.value;
      function update(){
        if(!input.validity.valid || input.value==="")return;
        lastValid=input.value;
        const [view,stats]=render(Number(input.value));
        el.querySelector(".study-view").innerHTML=view;
        el.querySelector(".classic-summary").innerHTML=Object.entries(stats)
          .map(([key,val])=>`<span>${key} <b>${val}</b></span>`).join("");
      }
      input.oninput=update;
      input.onchange=()=>{
        if(!input.validity.valid || input.value==="")input.value=lastValid;
        update();
      };
      update();
      return {input,buttons,set(value){input.value=value;update();}};
    }
    const bars=rows=>rows.map(([label,value,fraction],i)=>`<div class="study-bar">
      <div><span>${label}</span><strong>${value}</strong></div>
      <div class="study-track"><div style="width:${100*fraction}%" class="study-fill series-${i}"></div></div></div>`).join("");
    if(kind==="sounds"){
      const groups=[[1,2,3,4,5,6],[1,2,1,3,4,4],[1,1,1,2,2,2]];
      const total=sum(data.counts.map(sum));
      panel(select("Scoring rule",["Exact consonant","Four groups","Voicing only"]),i=>{
        let earned=0;
        const rows=data.counts.map((row,r)=>`<tr><th scope="row">${data.labels[r]}</th>${row.map((n,c)=>{
          if(groups[i][r]!==groups[i][c])return `<td>${n}</td>`;
          earned+=n;
          return `<td class="earns" aria-label="${n} counted as correct">${n}</td>`;
        }).join("")}</tr>`);
        return [`<table><caption>Spoken sounds in rows, heard sounds in columns. Bold cells earn credit.</caption>
          <thead><tr><th scope="col">↓ / →</th>${data.labels.map(l=>`<th scope="col">${l}</th>`).join("")}</tr></thead>
          <tbody>${rows.join("")}</tbody></table>`,
          {"Correct":earned+" / "+total,"Articulation score":(earned/total).toFixed(4)}];
      });
    }
    if(kind==="balance"){
      const keys=Object.keys(data.cases);
      panel(select("Scenario",keys),i=>{
        const [tn,fp,fn,tp]=data.cases[keys[i]];
        const accuracy=(tn+tp)/(tn+fp+fn+tp), f1=2*tp/(2*tp+fp+fn);
        const mcc=(tp*tn-fp*fn)/Math.sqrt((tp+fp)*(tp+fn)*(tn+fp)*(tn+fn));
        return [`<table><caption>Predictions in rows, actual outcomes in columns</caption>
          <thead><tr><th>Predicted</th><th scope="col">Actual −</th><th scope="col">Actual +</th></tr></thead>
          <tbody><tr><th scope="row">Negative</th><td class="earns">TN ${tn}</td><td>FN ${fn}</td></tr>
          <tr><th scope="row">Positive</th><td>FP ${fp}</td><td class="earns">TP ${tp}</td></tr></tbody></table>`,
          {Accuracy:accuracy.toFixed(2),F1:f1.toFixed(2),MCC:mcc.toFixed(2)}];
      });
    }
    if(kind==="prevalence"){
      const base=Math.round(100*data.prevalence);
      const ui=panel(slider("Prevalence (%)",1,99,base)+button("Try 25%")+button("Reset"),value=>{
        const p=value/100, se=data.sensitivity, sp=data.specificity;
        const ppv=se*p/(se*p+(1-sp)*(1-p)), npv=sp*(1-p)/(sp*(1-p)+(1-se)*p);
        return [bars([["Positive predictive value",pct(ppv),ppv],["Negative predictive value",pct(npv),npv]]),
          {Prevalence:value+"%",PPV:pct(ppv),NPV:pct(npv)}];
      });
      ui.buttons[0].onclick=()=>ui.set(25);
      ui.buttons[1].onclick=()=>ui.set(base);
    }
    if(kind==="forecast"){
      const n=data.series.length;
      const ui=panel(`<label>Series <input type="number" min="1" max="${n}" value="1" required> of ${n}</label>`+
        button("Previous")+button("Next"),value=>{
          const i=value-1, y=data.actual[i], methods=["Naive2","Theta"];
          const forecasts=[data.naive2[i],data.theta[i]];
          const {errors,labels,winner}=forecastComparison(y,forecasts);
          const scale=Math.max(...errors,Number.EPSILON);
          const rows=methods.map((name,j)=>[name+" · "+forecasts[j].toFixed(2),labels[j],errors[j]/scale]);
          const buttons=el.querySelectorAll("button");
          buttons[0].disabled=value===1;
          buttons[1].disabled=value===n;
          return [bars(rows),{Series:data.series[i],Actual:y.toFixed(2),"Lower error":winner}];
        });
      ui.buttons[0].onclick=()=>ui.set(Math.max(1,Number(ui.input.value)-1));
      ui.buttons[1].onclick=()=>ui.set(Math.min(n,Number(ui.input.value)+1));
    }
    if(kind==="residuals"){
      const limit=Math.ceil(Math.max(...data.residuals.flat().map(Math.abs)));
      panel(select("Model",["Common mean","Additive effects","Separate cell means"],1),i=>{
        const r=data.residuals[i], ss=sum(r.map(x=>x*x));
        const dots=r.map((v,j)=>`<circle cx="${42+392*j/(r.length-1)}" cy="${106-v*85/limit}" r="3.6" fill="currentColor">
          <title>Observation ${j+1} · ${v.toFixed(2)} hours</title></circle>`).join("");
        const plot=`<svg viewBox="0 0 450 232" role="img" aria-label="Residuals in hours by observation, from minus ${limit} to plus ${limit} hours">
          <path d="M36 21H440 M36 191H440" class="study-grid"/><path d="M36 106H440" stroke="currentColor"/>
          <text x="30" y="26" text-anchor="end">+${limit}</text><text x="30" y="111" text-anchor="end">0</text>
          <text x="30" y="196" text-anchor="end">−${limit}</text><text x="42" y="218">1</text>
          <text x="440" y="218" text-anchor="end">${r.length}</text>
          <text x="240" y="218" text-anchor="middle">Observation</text><g class="series-0">${dots}</g></svg>`;
        return ["Residuals in hours"+plot,{"RSS (paper units)":(ss/100).toFixed(4),
          "RMSE":Math.sqrt(ss/r.length).toFixed(2)+" h","Residual df":data.df[i]}];
      });
    }
    // Use the same scales for both ROC studies. The diagonal is y = x even when zoomed.
    function roc(curves,xMax,description,point){
      const x=u=>57+286*u/xMax, y=v=>300-286*v;
      const ticks=[0,.25,.5,.75,1].map(t=>`<path class="study-grid" d="M57 ${y(t)}H343 M${x(t*xMax)} 14V300"/>
        <text x="49" y="${y(t)+5}" text-anchor="end">${Number(t.toFixed(2))}</text>
        <text x="${x(t*xMax)}" y="319" text-anchor="middle">${Number((t*xMax).toFixed(3))}</text>`).join("");
      return `<svg viewBox="0 0 364 350" class="study-roc" role="img" aria-label="${description}">
        ${ticks}<text x="200" y="344" text-anchor="middle">False positive rate</text>
        <text transform="translate(13 157) rotate(-90)" text-anchor="middle">True positive rate</text>
        <path d="M57 300L343 ${y(xMax)}" stroke="currentColor" opacity=".55" stroke-dasharray="3 4"/>
        ${curves.map((curve,i)=>`<polyline points="${curve.map(([u,v])=>x(u)+","+y(v)).join(" ")}"
          class="series-${i}" stroke="currentColor" stroke-width="3" stroke-linejoin="round"
          stroke-dasharray="${i?"6 4":"none"}" fill="none"/>`).join("")}
        ${point?`<circle cx="${x(point[0])}" cy="${y(point[1])}" r="7" fill="currentColor" stroke="var(--bg,#fff)" stroke-width="2"/>`:""}
        </svg>`;
    }
    if(kind==="steps"){
      const positives=sum(data.truth), n=data.truth.length, negatives=n-positives;
      const curve=[[0,0]];
      let hits=0;
      data.truth.forEach((truth,i)=>{
        hits+=truth;
        curve.push([(i+1-hits)/negatives,hits/positives]);
      });
      panel(slider("Cases flagged",0,n,6),k=>{
        const [fp,tp]=curve[k], correct=tp*positives+(1-fp)*negatives;
        const rule=k?"Score ≥ "+data.scores[k-1]:"None flagged";
        const row=data.truth.map((value,i)=>`<span class="${i<k?"earns":""}" title="Score ${data.scores[i]}">${value?"+":"−"}</span>`).join("");
        return [`<strong>${k} of ${n} · ${rule}</strong><div class="study-strip" aria-hidden="true">${row}</div>
          <small>Actual class in descending score order. Bold symbols are flagged.</small>`+
          roc([curve],1,`ROC point at false positive rate ${fp} and true positive rate ${tp}`,curve[k]),
          {"True positives":Math.round(tp*positives),"False positives":Math.round(fp*negatives),
            Accuracy:pct(correct/n)}];
      });
    }
    if(kind==="region"){
      // Keep vertical steps at the boundary. Interpolate only the crossing segment.
      function clip(curve,limit){
        const stop=curve.findIndex(([x])=>x>limit);
        if(stop<0)return curve;
        const [x,y]=curve[stop-1], [x1,y1]=curve[stop];
        const points=curve.slice(0,stop);
        if(x<limit)points.push([limit,y+(limit-x)*(y1-y)/(x1-x)]);
        return points;
      }
      function area(points){
        let result=0;
        for(let i=1;i<points.length;i++){
          const [x,y]=points[i-1], [x1,y1]=points[i];
          result+=(x1-x)*(y+y1)/2;
        }
        return result.toFixed(4);
      }
      panel(select("ROC region",["Full curve","90–100% specificity"]),i=>{
        const limit=i ? 0.1 : 1, label=i?"Raw partial area":"Full AUC";
        const curves=[data.wfns,data.s100b].map(c=>clip(c,limit));
        return [`<div class="study-key"><span class="series-0">WFNS</span><span class="series-1">S100B</span></div>`+
          roc(curves,limit,`${label} for two markers on 113 public cases`),
          {Measure:label,WFNS:area(curves[0]),S100B:area(curves[1])}];
      });
    }
  }
  function classic(el){
    if(el.dataset.ready)return;
    if(el.dataset.values){
      study(el,JSON.parse(el.dataset.values));
      el.dataset.ready="true";
      return;
    }
    const numbers=key=>el.dataset[key].split(",").map(Number);
    const sum=a=>a.reduce((x,y)=>x+y,0);
    if(el.dataset.classic==="rain"){
      const rain=numbers("outcomes"), original=numbers("prob");
      el.innerHTML=`<div class="classic-actions"><strong>Ten forecasts</strong>
        <button type="button">Use 30% throughout</button><button type="button">Reset</button></div>
        <div class="rain-row rain-key"><span>Result</span><span>Chance of rain</span><span>Error²</span></div>
        ${rain.map((y,i)=>`<label class="rain-row">
          <span>${i+1} · ${y?"Rain":"Dry"}</span>
          <input aria-label="Rain probability for forecast ${i+1}" type="range" min="0" max="100" step="5" value="${original[i]}">
          <b></b><span class="rain-error"></span></label>`).join("")}
        <div class="classic-summary" aria-live="polite"></div>`;
      const inputs=Array.from(el.querySelectorAll("input"));
      function score(){
        const loss=sum(inputs.map((input,i)=>{
          const error=(+input.value/100-rain[i])**2;
          input.setAttribute("aria-valuetext",input.value+"%");
          input.nextElementSibling.textContent=input.value+"%";
          input.parentNode.querySelector(".rain-error").textContent=error.toFixed(4);
          return error;
        }))/inputs.length;
        el.querySelector(".classic-summary").innerHTML=
          `<span>Binary score <b>${+loss.toFixed(6)}</b></span><span>Original score <b>${+(2*loss).toFixed(6)}</b></span>`;
      }
      el.addEventListener("input",score);
      const [constant,reset]=el.querySelectorAll("button");
      constant.onclick=()=>{inputs.forEach(x=>{x.value=30});score()};
      reset.onclick=()=>{inputs.forEach((x,i)=>{x.value=original[i]});score()};
      score();
    }else{
      const normal=numbers("normal"),abnormal=numbers("abnormal");
      const n=sum(normal),p=sum(abnormal);
      const points=Array.from({length:6},(_,i)=>{
        const fp=sum(normal.slice(i)),tp=sum(abnormal.slice(i));
        return {fp,tp,x:48+260*fp/n,y:234-212*tp/p};
      });
      const area=sum(abnormal.map((count,i)=>count*(sum(normal.slice(0,i))+normal[i]/2)))/(n*p);
      const line=points.map(pt=>pt.x+","+pt.y).join(" ");
      el.innerHTML=`<div class="ct-grid">
        <svg viewBox="0 0 332 282" role="img" aria-label="ROC curve for the five ratings with a moving point for the selected decision rule">
        <path d="M48 22V234H308" fill="none" stroke="currentColor"/>
        <path d="M48 234L308 22" stroke="currentColor" opacity=".5" stroke-dasharray="4 4"/>
        <polygon points="${line} 308,234" fill="var(--accent,#00756b)" opacity=".09"/>
        <polyline points="${line}" fill="none" stroke="var(--accent,#00756b)" stroke-width="3"/>
        ${points.map(pt=>`<circle cx="${pt.x}" cy="${pt.y}" r="3.5" fill="var(--accent,#00756b)"/>`).join("")}
        <circle class="ct-point" r="7" fill="var(--dot,#df7227)" stroke="var(--bg,#fff)" stroke-width="2"/>
        <g fill="currentColor" text-anchor="middle" font-size="12">
        ${[0,.5,1].map(v=>`<text x="${48+260*v}" y="251">${v}</text><text x="32" y="${238-212*v}">${v}</text>`).join("")}
        <text x="178" y="273">False positive rate</text>
        <text transform="translate(12 128) rotate(-90)">True positive rate</text></g></svg>
        <div><label>Flag as abnormal<select>
        ${points.map((pt,i)=>`<option value="${i}" ${i===3?"selected":""}>${i===5?"No ratings":i===4?"Rating 5 only":"Rating "+(i+1)+" or above"}</option>`).join("")}
        </select></label><div aria-live="polite" class="ct-results"></div></div></div>`;
      const rule=el.querySelector("select"),dot=el.querySelector(".ct-point");
      rule.onchange=()=>{
        const {x,y,tp,fp}=points[+rule.value];
        dot.setAttribute("cx",x);dot.setAttribute("cy",y);
        el.querySelector(".ct-results").innerHTML=
          `<span>True positives <b>${tp} of ${p}</b></span><span>False positives <b>${fp} of ${n}</b></span>
           <span>Sensitivity <b>${(100*tp/p).toFixed(1)}%</b></span><span>Specificity <b>${(100*(1-fp/n)).toFixed(1)}%</b></span>
           <span>ROC AUC <b>${area.toFixed(4)}</b></span>`;
      };
      rule.onchange();
    }
    el.dataset.ready="true";
  }
  function benchmark(el){
    if(el.dataset.ready)return;
    const filters=el.querySelector(".mm-filters");
    const selects=Array.from(filters.querySelectorAll("select"));
    function update(){
      const key=selects.map(field=>field.value).join("-");
      el.querySelectorAll("[data-run]").forEach(run=>{run.hidden=run.dataset.run!==key});
    }
    filters.addEventListener("change",update);
    update();
    filters.hidden=false;
    el.dataset.ready="true";
  }
  function picker(el){
    if(el.dataset.ready)return;
    const filters=el.querySelector(".mm-filters"),count=el.querySelector(".mm-count");
    const selects=Array.from(filters.querySelectorAll("select")),rows=Array.from(el.querySelectorAll("tbody tr"));
    const clear=document.createElement("button");
    clear.type="button";clear.textContent="Show all";
    clear.addEventListener("click",()=>{selects.forEach(field=>{field.value=""});update();selects[0].focus()});
    function update(){
      const chosen=Object.fromEntries(selects.map(field=>[field.name,field.value]));
      rows.forEach(row=>{row.hidden=!fits(row.dataset,chosen)});
      const shown=rows.filter(row=>!row.hidden).length;
      count.firstChild.textContent=shown?shown+" of "+rows.length+" rows":"No function fits all of these. Change a filter.";
      el.querySelector("table").hidden=!shown;
      clear.hidden=!selects.some(field=>field.value);
    }
    // The button sits beside the live text, so that it isn't read out with each count.
    const line=document.createElement("div");line.className="mm-line";
    count.before(line);line.append(count,clear);
    filters.addEventListener("change",update);
    update();
    filters.hidden=count.hidden=false;
    el.dataset.ready="true";
  }
  function probabilities(el){
    if(el.dataset.ready)return;
    const list=k=>el.dataset[k].split(",").map(Number),y=list("y"),models={A:list("a"),B:list("b")},cut=+el.dataset.cut;
    const events=y.reduce((a,b)=>a+b,0);
    const slider=(name,label,cls="")=>'<label class="'+cls+'"><span>'+label+'</span><input type="range" min="0" max="100" step="1" aria-label="'+label+'" data-if="'+name+'"><b></b></label>';
    const panel=document.createElement("div");
    panel.innerHTML='<div class="if-head">'+Object.keys(models).map(k=>'<button type="button" data-model="'+k+'">Model '+k+'</button>').join("")+'</div>'+
      '<svg viewBox="0 0 600 92" role="img"></svg>'+
      '<div class="if-controls">'+y.map((v,i)=>slider(i,"Case "+(i+1)+(v?" · event":" · no event"),v?"if-event":"")).join("")+slider("cut","Cutoff","if-cut")+'</div>'+
      '<dl>'+[["auc","AUC"],["brier","Brier score"],["logLoss","Log loss"],["recall","Recall"],["precision","Precision"]].map(([k,v])=>'<div><dt>'+v+'</dt><dd data-out="'+k+'"></dd></div>').join("")+'</dl>'+
      '<p aria-live="polite"></p>';
    const fields=Array.from(panel.querySelectorAll("input")),buttons=Array.from(panel.querySelectorAll("button")),svg=panel.querySelector("svg");
    const at=v=>20+5.6*v;
    function load(k){models[k].forEach((v,i)=>{fields[i].value=v});fields[y.length].value=cut;update()}
    function update(){
      const values=fields.map(field=>+field.value),p=values.slice(0,-1),c=values[y.length],r=whatIf(y,p,c);
      fields.forEach((field,i)=>{field.nextElementSibling.textContent=prob(values[i]);field.setAttribute("aria-valuetext",prob(values[i]))});
      buttons.forEach(b=>b.setAttribute("aria-pressed",String(c===cut&&models[b.dataset.model].every((v,i)=>v===p[i]))));
      panel.querySelectorAll("[data-out]").forEach(out=>{out.textContent=fmt(r[out.dataset.out])});
      // Cases with the same probability are stacked.
      svg.innerHTML='<rect x="'+at(c)+'" y="6" width="'+(580-at(c))+'" height="58" class="if-flagged"/>'+
        '<path d="M20 64H580" class="if-line"/><path d="M'+at(c)+' 6V64" class="if-cutline"/>'+
        [0,25,50,75,100].map(v=>'<text x="'+at(v)+'" y="86" text-anchor="middle">'+(v/100)+'</text>').join("")+
        p.map((v,i)=>{const under=p.slice(0,i).filter(u=>u===v).length;
          return '<circle cx="'+at(v)+'" cy="'+(53-15*under)+'" r="7" class="'+(y[i]?"if-dot":"if-ring")+'"/>'}).join("");
      svg.setAttribute("aria-label","The four probabilities on a line from 0 to 1. "+p.map((v,i)=>"Case "+(i+1)+(y[i]?", an event, ":", not an event, ")+"at "+prob(v)).join(". ")+". The cutoff is "+prob(c)+".");
      const flagged=r.tp+r.fp;
      panel.querySelector("p").textContent="Above "+prob(c)+" the model flags "+(flagged?flagged+" of the "+y.length+" cases, "+r.tp+" of them events":"nobody")+
        ". It misses "+r.fn+" of the "+events+" events. The event comes first in "+r.pairs.wins+" of "+r.pairs.count+" pairs"+
        (r.pairs.ties?", and "+r.pairs.ties+(r.pairs.ties===1?" is tied.":" are tied."):".");
    }
    panel.addEventListener("input",update);
    buttons.forEach(b=>b.addEventListener("click",()=>load(b.dataset.model)));
    load("A");
    el.replaceChildren(panel);
    el.dataset.ready="true";
  }
  function start(scope){
    scope.querySelectorAll(".mm-picker").forEach(picker);
    scope.querySelectorAll(".what-if").forEach(probabilities);
    scope.querySelectorAll(".classic-lab").forEach(classic);
    scope.querySelectorAll(".mm-bench").forEach(benchmark);
    scope.querySelectorAll(".mm-lab[data-metric]").forEach(el=>mount(el,el.dataset.metric));
  }
  host.MMLab={start};
  function native(){
    document.querySelectorAll("main#main .classic-lab").forEach(classic);
    document.querySelectorAll("main#main .mm-bench").forEach(benchmark);
    document.querySelectorAll("main#main .mm-picker").forEach(picker);
    document.querySelectorAll("main#main .what-if").forEach(probabilities);
    const description=document.querySelector("main#main .ref-description");
    const k=location.pathname.split("/").pop().replace(/\.html$/,"");
    if(!description||!names.includes(k)||document.querySelector(".mm-lab"))return;
    const el=document.createElement("div");el.className="mm-lab";el.dataset.metric=k;
    description.after(el);mount(el,k);
  }
  if(document.readyState==="loading")document.addEventListener("DOMContentLoaded",native);else native();
})(globalThis);
