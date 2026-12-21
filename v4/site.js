"use strict";
const $=id=>document.getElementById(id), db=JSON.parse($("data").textContent);
const names={elastic:"Elastic net",svm:"Linear SVM",bayes:"Naïve Bayes",tree:"XGBoost"};
const palette={elastic:"#006c67",svm:"#345998",bayes:"#a83e21",tree:"#784982"};
const readers=Object.keys(names),years=[...new Set(db.models.map(x=>x.year))].sort((a,b)=>a-b);
const human=t=>["marx","aristotle","tocqueville"].includes(t)?t[0].toUpperCase()+t.slice(1):t;
const format=x=>x==null?"—":x.toFixed(3),signed=x=>(x>0?"+":"")+(x!==0&&Math.abs(x)<.0005?x.toPrecision(2):format(x));
const num=x=>x.toLocaleString("en"),pc=x=>(100*x).toFixed(2)+"%";
const esc=x=>String(x).replaceAll("&","&amp;").replaceAll("<","&lt;").replaceAll(">","&gt;").replaceAll('"',"&quot;");
const options=(id,items,select)=>{for(const [key,val] of items)$(id).add(new Option(val,key));$(id).value=select};
const yearOpts=a=>a.map(y=>[y,y+"s"]);
const targets=["democracy","liberty","freedom"].filter(t=>db.models.some(m=>m.target===t));
const multi=targets.length>1;
const dbm=new Map(db.models.map(r=>[r.target+r.tag+r.year,r]));
let target="democracy",available=[],pinSets={};
const ym=(t,y,w=target)=>dbm.get(w+t+y);
const label=t=>t[0].toUpperCase()+t.slice(1);
$("targets").hidden=$("across").hidden=$("worksets").hidden=!multi;
if(multi){
 document.title="Democracy, liberty and freedom · 1700–2019";
 $("worksets").textContent="Each reader predicts one exact noun in its own workset. The same label rule (NN, NNP or NNS) and the same four model recipes apply to all three words. The samples can overlap across targets. Each workset keeps bibliographic records separate across training, calibration and testing. The conditional experiment covers democracy alone.";
}
options("reader",Object.entries(names),"elastic");
const periods=[...new Set(db.context.map(d=>d.year))].sort((a,b)=>a-b);
const conditions=["marx","aristotle","tocqueville","liberty","freedom","equality","class","socialism","education","church"];
options("period",yearOpts(periods),1970);
options("condition",conditions.map(t=>[t,human(t)]),"marx");
let pins=["liberty","freedom"],limit=18,cache="",index,wordList,heatWords;
const intro={atlas:$("intro").innerHTML,contexts:"Does the vocabulary that predicts democracy change when a page also mentions Marx, Aristotle or another term?",notes:"A guide to the data, the four classifiers and the limits of historical interpretation."};
function changePage(p){
 if(!Object.hasOwn(intro,p))p="atlas";
 for(const key of Object.keys(intro))$(key).hidden=key!==p;
 for(const b of document.querySelectorAll("[data-page]"))b.setAttribute("aria-pressed",b.dataset.page===p);
 $("intro").innerHTML=intro[p];
 $("headline").textContent=p==="contexts"?"democracy":target;
}
for(const b of document.querySelectorAll("[data-page]"))b.onclick=()=>{
 location.hash="view-"+(multi&&b.dataset.page==="atlas"?target:b.dataset.page);
 changePage(b.dataset.page);
};
const view=()=>location.hash.slice(1).replace(/^view-/,"");
function route(){
 const key=view();
 if(targets.includes(key)&&target!==key)selectTarget(key);
 else changePage(targets.includes(key)?"atlas":key);
}
window.onhashchange=route;
function selectTarget(t){
 if(!targets.includes(t))return;
 const y=+$("year").value||(multi?1830:1940);
 if(available.length)pinSets[target]=pins;
 target=t;
 pins=pinSets[t]||targets.filter(w=>w!==t);
 if(!multi)pins=pinSets[t]||["liberty","freedom"];
 cache="";limit=18;
 available=years.filter(a=>ym("elastic",a));
 $("year").innerHTML="";
 const nearest=available.reduce((a,b)=>Math.abs(b-y)<Math.abs(a-y)?b:a);
 options("year",yearOpts(available),nearest);
 $("scope").textContent=available.length+" of "+years.length+" decades · "+num(available.reduce((n,a)=>n+ym("elastic",a).test_n,0))+" test volumes";
 if(!$("targetButtons").innerHTML)$("targetButtons").innerHTML=targets.map(w=>'<button data-outcome="'+w+'" aria-pressed="'+(w===t)+'">'+label(w)+'</button>').join("");
 for(const b of document.querySelectorAll("[data-outcome]"))b.setAttribute("aria-pressed",b.dataset.outcome===t);
 $("gapLegend").hidden=available.length===years.length;
 $("notice").textContent=available.includes(y)?"":label(t)+" is unavailable in the "+y+"s. Showing the "+nearest+"s.";
 intro.atlas="If we hide the word <i>"+t+"</i>, which words on the page give it away? Four classifiers read the same books from the <i>"+t+"</i> workset.";
 render();changePage("atlas");
}
$("targetButtons").onclick=e=>{
 const key=e.target.dataset.outcome;
 if(key){selectTarget(key);location.hash="view-"+key}
};
function chart(){
 const tag=$("reader").value,year=+$("year").value,k=$("metric").value,model=ym(tag,year);
 const v=db.models.map(d=>d[k]),step=k==="ap"||k==="f1"?.1:k==="roc"?.1:.05;
 const lo=k==="roc"?Math.max(0,Math.floor(Math.min(...v)/step)*step):0;
 const hi=Math.ceil(Math.max(...v)/step)*step;
 const X=i=>61+i*24,Y=a=>248-211*(a-lo)/(hi-lo);
 const selected=years.indexOf(year);
 document.documentElement.style.setProperty("--active",palette[tag]);
 $("prev").disabled=year===available[0];$("next").disabled=year===available.at(-1);
 let svg='<svg role="img" aria-label="'+names[tag]+' in the '+year+'s, '+format(model[k])+'" viewBox="0 0 837 284"><defs><pattern id="missing" width="7" height="7" patternUnits="userSpaceOnUse"><path d="M0 7 L7 0" stroke="#c9d1cd"/></pattern></defs>';
 years.forEach((y,i)=>{
  const m=ym(tag,y);
  if(!m||m.cap<3000)svg+='<rect x="'+(X(i)-12)+'" width="24" y="19" height="231" fill="'+(m?"#eee4d5":"url(#missing)")+'"/>';
 });
 for(let g=lo;g<=hi+1e-8;g+=step){
  svg+='<path d="M49 '+Y(g)+' H817" stroke="#ccd3ca"/><text x="39" y="'+(Y(g)+4)+'" text-anchor="end">'+g.toFixed(k==="loss"?2:1)+'</text>';
 }
 svg+='<line x1="'+X(selected)+'" x2="'+X(selected)+'" y1="16" y2="250" stroke="#a16622" stroke-width="1.6" stroke-dasharray="3 3"/>';
 for(const t of [...readers.filter(r=>r!==tag),tag]){
  const pts=years.map((y,i)=>ym(t,y)?[X(i),Y(ym(t,y)[k])]:null);
  const path=pts.map((p,i)=>p?((pts[i-1]?"L":"M")+p.join(" ")):"").join(" ");
  svg+='<path fill="none" stroke="'+palette[t]+'" stroke-opacity="'+(t===tag?1:.55)+'" stroke-width="'+(t===tag?3.2:1.7)+'" d="'+path+'"/>';
  pts.forEach((p,i)=>{if(p&&(t===tag||i===selected||(!pts[i-1]&&!pts[i+1])))svg+='<circle cx="'+p[0]+'" cy="'+p[1]+'" r="'+(i===selected?5:3.1)+'" fill="'+palette[t]+'" stroke="white" stroke-width="1.3"/>'});
 }
 years.forEach((y,i)=>{
  const title=y+"s · "+(!ym(tag,y)?"Unavailable":readers.map(t=>names[t]+" "+format(ym(t,y)[k])).join(" · "));
  svg+='<g '+(ym(tag,y)?'data-year="'+y+'"':'style="cursor:default"')+'><title>'+title+'</title><rect class="target" x="'+(X(i)-12)+'" y="10" width="24" height="252" fill="transparent"/>'+(i%4===0||i===31?'<text x="'+X(i)+'" y="274" text-anchor="middle">'+y+'</text>':"")+'</g>';
 });
 $("plot").innerHTML=svg+"</svg>";
 $("scores").innerHTML=readers.map(t=>'<button data-model="'+t+'" aria-pressed="'+(t===tag)+'"><span class="dot" style="background:'+palette[t]+'"></span>'+names[t]+'<b>'+format(ym(t,year)[k])+'</b></button>').join("");
 $("sample").innerHTML="Up to "+num(model.cap)+" training volumes per draw. "+num(model.hits)+" of "+num(model.pages)+" pages in "+model.test_n+" test books contained the noun "+target+" ("+pc(model.hits/model.pages)+").";
 $("metricnote").textContent=({ap:"Average precision rewards ranking pages with "+target+" near the top. ",roc:"ROC AUC measures how often a positive page outranks a negative page. ",f1:"F1 balances precision and recall at a threshold chosen on calibration books. ",loss:"Log loss measures the quality of probability estimates. Lower is better. "})[k]+"Each value averages five draws."+(k==="ap"?" "+names[tag]+" ranged from "+format(model.ap_min)+" to "+format(model.ap_max)+" in the "+year+"s.":"");
}
function lookup(y,t,p){
 const a=db.words[target+" "+y+" "+t+" "+p]||[[],[],[],[]];
 return a[0].map((w,i)=>({word:w,draws:a[1][i],rank:a[2][i],mass:a[3][i]}));
}
function buildIndex(){
 const tag=$("reader").value,pos=$("pos").value;
 if(cache===target+tag+pos)return;
 cache=target+tag+pos;index=new Map();
 for(const y of years)for(const r of lookup(y,tag,pos)){
   if(!index.has(r.word))index.set(r.word,{word:r.word,byYear:{},total:0,max:-1});
   const w=index.get(r.word);w.byYear[y]=r;w.total+=r.draws;
   if(r.mass>w.max){w.peak=y;w.max=r.mass}
 }
 wordList=[...index.values()].sort((a,b)=>b.total-a.total||b.max-a.max);
 $("suggest").innerHTML=wordList.map(w=>'<option value="'+esc(w.word)+'"></option>').join("");
}
function info(word,y){
 const r=index.get(word)?.byYear[y];
 return word+" · "+y+"s · "+(r?r.draws+"/5 draws in the top 50 · Median rank "+r.rank+" when listed · Mean share "+pc(r.mass):"Outside the top 50 in all five draws");
}
function heat(){
 buildIndex();
 const y=+$("year").value,t=$("reader").value,p=$("pos").value,rows=$("rows").value,mass=$("colour").value==="mass";
 $("assocTitle").textContent=names[t]+" · "+y+"s";
 $("why").textContent=({elastic:"Positive elastic-net coefficients",svm:"Positive SVM weights",bayes:"Positive differences in word probabilities between pages with and without "+target,tree:"Tree split gain in either direction"})[t]+". Darker tiles show "+(mass?"larger shares on a square-root scale.":"more appearances in the top 50.")+" A blank means the word missed the top 50 in every draw.";
 let pool=rows==="decade"?lookup(y,t,p).map(a=>index.get(a.word)):wordList;
 pool=pool.filter(a=>!pins.includes(a.word));
 const chosen=pool.slice(0,limit);
 if(rows==="peaks")chosen.sort((a,b)=>a.peak-b.peak||b.total-a.total);
 heatWords=[...pins.map(w=>index.get(w)||{word:w,byYear:{},max:0}),...chosen];
 const top=Math.max(1e-10,...heatWords.map(w=>w.max));
 const rgb=palette[t].slice(1).match(/../g).map(x=>parseInt(x,16));
 const fill=f=>"rgb("+rgb.map((a,i)=>Math.round([239,239,231][i]*(1-f)+f*a))+")";
 $("key").innerHTML=(mass?"0%":"0")+[0,.2,.4,.6,.8,1].map(n=>'<span style="background:'+fill(n)+'"></span>').join("")+(mass?pc(top):"5 draws");
 $("pins").innerHTML=pins.map(w=>'<button data-remove="'+esc(w)+'" title="Remove pinned word">'+esc(w)+' ×</button>').join("");
 let html='<div class="line head"><span></span>'+years.map(a=>'<button '+(ym(t,a)?"":"disabled ")+'data-year="'+a+'" class="'+(a===y?"chosen":"")+'">'+a+'</button>').join("")+"</div>";
 for(const row of heatWords){
  const word=row.word;
  html+='<div class="line '+(pins.includes(word)?"pinned":"")+'"><button class="word" title="Pin or unpin '+esc(word)+'" data-word="'+esc(word)+'">'+esc(word)+'</button>';
  for(const a of years){
   if(!ym(t,a)){html+='<button class="gap" disabled title="No results for '+a+'s" aria-label="'+a+'s unavailable"></button>';continue}
   const r=row.byYear[a],colour=r?(mass?Math.sqrt(r.mass/top):r.draws/5):0;
   html+='<button class="cell '+(a===y?"chosen":"")+'" data-wordcell="'+esc(word)+'" data-year="'+a+'" tabindex="'+(a===y?0:-1)+'" aria-label="'+esc(info(word,a))+'" style="background:'+fill(colour)+';color:'+(colour>.7?"#fff":"#163b40")+'">'+(r&&rows==="peaks"&&a===row.peak?"◆":"")+'</button>';
  }
  html+="</div>";
 }
 $("heat").innerHTML=html;
 $("hover").textContent="Hover or focus a tile for its rank and share. Select a column to change decade. Select a word to pin it."+(rows==="peaks"?" ◆ marks each unpinned word’s peak share.":"");
 $("more").hidden=pool.length<=18;
 $("more").textContent=limit<pool.length?"Show more words":"Show fewer words";
 $("compareTitle").textContent="Leading words in the "+y+"s";
 $("lists").innerHTML=readers.map(a=>'<div class="card" style="--c:'+palette[a]+'"><h4>'+names[a]+'</h4>'+lookup(y,a,p).slice(0,12).map(w=>'<div class="entry"><button data-word="'+esc(w.word)+'" title="Follow '+esc(w.word)+'">'+esc(w.word)+'</button><b>'+w.draws+'/5</b></div>').join("")+"</div>").join("");
}
function pairChart(y){
 const reader=$("reader").value;
 $("pairNote").textContent=names[reader]+" · "+(reader==="tree"?"Split gain can indicate either a positive or a negative association.":"Only positive weights count.")+" Choose a reader in the chart above.";
 let html='<div class="line head"><span>Predictor → Target</span>'+years.map(a=>'<button data-column="'+a+'" class="'+(a===y?"chosen":"")+'" '+(available.includes(a)?"":"disabled")+'>'+a+'</button>').join("")+"</div>";
 const shades=["#faf8f2","#deebe4","#b3d6c9","#73b7a5","#237f76","#075954"];
 for(const t of targets)for(const w of targets.filter(w=>w!==t)){
  html+='<div class="line"><span class="word">'+w+' → <b>'+t+'</b></span>';
  for(const a of years){
   if(!ym(reader,a,t)){html+='<button disabled class="gap" title="Unavailable" aria-label="Unavailable"></button>';continue}
   const count=db.words[[t,a,reader,"all"].join(" ")];
   const n=count?.[1][count[0].indexOf(w)]||0;
   const tip=a+"s · "+w+" predicting "+t+" · "+n+"/5 draws";
   html+='<button data-jump="'+t+'" data-predictor="'+w+'" data-column="'+a+'" class="cell '+(a===y?"chosen":"")+'" style="background:'+shades[n]+';color:'+(n>=4?"white":"#123a40")+'" title="'+tip+'" aria-label="'+tip+'">'+(n||"")+'</button>';
  }
  html+="</div>";
 }
 $("pairs").innerHTML=html;
}
$("pairs").onclick=e=>{
 const {jump:t,column,predictor}=e.target.dataset;
 if(!column)return;
 if(t){
  selectTarget(t);location.hash="view-"+t;
  $("pos").value="all";
  pins=[predictor,...pins.filter(w=>w!==predictor)].slice(0,8);
 }
 jump(column);
 if(t)$("assocTitle").scrollIntoView();
};
function render(){
 chart();heat();
 if(!multi)return;
 const y=+$("year").value,k=$("metric").value;
 pairChart(y);
 $("comparison").innerHTML=table([y+"s · "+({ap:"AP",f1:"F1",loss:"Log loss",roc:"ROC AUC"})[k],"Test pages","Positive rate",...Object.values(names)],
 targets.map(w=>{
  const m=ym("elastic",y,w);
  return '<tr class="'+(target===w?"active":"")+'"><th>'+label(w)+'</th>'+(m?'<td>'+num(m.pages)+'</td><td>'+pc(m.hits/m.pages)+'</td>'+readers.map(t=>'<td>'+format(ym(t,y,w)[k])+'</td>').join(""):'<td colspan="6">Unavailable</td>')+'</tr>';
 }));
}
function jump(y){y=Number(y);if(available.includes(y)){$("notice").textContent="";$("year").value=y;render()}}
function pin(w,remove=false){
 if(remove)pins=pins.filter(x=>x!==w);
 else pins=[w,...pins.filter(x=>x!==w)].slice(0,8);
 heat();
 $("notice").textContent=remove?"":index.has(w)?"Following "+w+" across decades.":"No top-50 entries for "+w+" under the current reader and word type.";
}
$("scores").onclick=e=>{const b=e.target.closest("[data-model]");if(b){$("reader").value=b.dataset.model;render()}};
$("plot").onclick=e=>{const g=e.target.closest("[data-year]");if(g)jump(g.dataset.year)};
$("prev").onclick=()=>jump(available[available.indexOf(+$("year").value)-1]);
$("next").onclick=()=>jump(available[available.indexOf(+$("year").value)+1]);
$("heat").onclick=e=>{const d=e.target.dataset;if(d.year)jump(d.year);if(d.word)pin(d.word,pins.includes(d.word))};
$("heat").onmouseover=$("heat").onfocusin=e=>{const d=e.target.dataset;if(d.wordcell)$("hover").textContent=info(d.wordcell,+d.year)};
$("heat").onkeydown=e=>{const b=e.target;if(!b.dataset.wordcell)return;let next=e.key==="ArrowLeft"?b.previousElementSibling:e.key==="ArrowRight"?b.nextElementSibling:null;while(next?.disabled)next=e.key==="ArrowLeft"?next.previousElementSibling:next.nextElementSibling;if(next?.dataset.wordcell){e.preventDefault();next.focus()}};
$("pins").onclick=e=>{if(e.target.dataset.remove)pin(e.target.dataset.remove,true)};
$("lists").onclick=e=>{if(e.target.dataset.word){pin(e.target.dataset.word);$("assocTitle").scrollIntoView()}};
$("query").onsubmit=e=>{e.preventDefault();const word=$("search").value.trim().toLowerCase();if(!/^\p{L}+$/u.test(word)){$("notice").textContent="Enter one word using letters only.";return}pin(word);$("search").value=""};
$("more").onclick=()=>{limit=$("more").textContent.includes("fewer")?18:limit+20;heat()};
$("download").onclick=()=>{
 const rows=["target,reader,pos,word,decade,draws_top50,median_rank_when_listed,mean_share_zero_if_unlisted"];
 for(const w of heatWords)for(const y of years){const r=w.byYear[y];rows.push([target,$("reader").value,$("pos").value,w.word,y,available.includes(y)?(r?.draws||0):"",r?.rank??"",available.includes(y)?(r?.mass||0):""].join(","))}
 const a=document.createElement("a");a.href=URL.createObjectURL(new Blob([rows.join("\n")],{type:"text/csv;charset=utf-8"}));a.download=target+"-"+$("reader").value+"-"+$("pos").value+".csv";a.click();setTimeout(()=>URL.revokeObjectURL(a.href),1000)
};
for(const id of ["year","reader","metric","pos","rows","colour"])$(id).onchange=()=>{if(id==="rows")limit=18;$("notice").textContent="";render()};
const methods={pooled:"Shared word weights",separate:"Trained with the term",absent:"Trained without the term",interaction:"Shared + interactions"};
function table(head,body){return "<thead><tr>"+head.map(x=>"<th>"+x+"</th>").join("")+"</tr></thead><tbody>"+body.join("")+"</tbody>"}
function contexts(){
 const y=+$("period").value,t=$("condition").value,mask=$("mask").value,all=db.context.filter(x=>x.term===t&&x.mask===mask);
 const get=(a,k)=>all.find(r=>r.year===a&&r.method===k);
 const s=get(y,"pooled"),w=human(t);
 $("ctitle").textContent="Democracy with "+w+" · "+y+"s";
 $("caseBody").hidden=!s;
 $("caseInfo").textContent=s?num(s.test_pos)+" of "+num(s.test_pages)+" unseen pages mentioning "+w+" contained democracy ("+pc(s.prevalence)+"), across "+num(s.test_records)+" test records. Each training arm used "+num(s.train_pos)+" positive and "+num(s.train_neg)+" negative pages.":"Only two records had a joint page with Marx in the 1860s. No comparison was fitted. Choose a later decade.";
 if(s){
  $("caseScores").innerHTML=table(["Method","Average precision","Change vs shared","95% bootstrap interval"],Object.keys(methods).map(k=>{
   const a=get(y,k);
   return "<tr><th>"+methods[k]+"</th><td>"+format(a.ap)+'</td><td class="'+(a.lo>0?"gain":a.hi<0?"drop":"")+'">'+(k==="pooled"?"—":signed(a.delta))+"</td><td>"+(k==="pooled"?"—":signed(a.lo)+" to "+signed(a.hi))+"</td></tr>";
  }));
  const labels={separate:"With "+w,absent:"Without "+w,change:"Stronger with "+w,decrease:"Weaker with "+w};
  $("clists").innerHTML=Object.keys(labels).map((k,i)=>{
   const r=db.terms[mask+" "+y+" "+t+" "+k]||[[],[]];
   return '<div class="card" style="--c:'+["#006c67","#345998","#006c67","#a83e21"][i]+'"><h4>'+labels[k]+'</h4>'+(r[0].slice(0,12).map((a,j)=>'<div class="entry"><span>'+esc(a)+'</span><b>'+signed(r[1][j])+'</b></div>').join("")||"No nonzero weights")+"</div>";
  }).join("");
 }
 $("ctable").innerHTML=table(["Decade","Positive pages","Shared","With term","Without term","Interactions"],periods.map(a=>{
  const entry=get(a,"pooled");
  return '<tr class="'+(a===y?"active":"")+'"><th><button data-period="'+a+'">'+a+'s</button></th><td>'+(entry?pc(entry.prevalence):"Insufficient data")+"</td>"+Object.keys(methods).map(k=>"<td>"+format(get(a,k)?.ap)+"</td>").join("")+"</tr>";
 }));
}
$("ctable").onclick=e=>{if(e.target.dataset.period){$("period").value=e.target.dataset.period;contexts();$("ctitle").scrollIntoView()}};
$("condition").onchange=$("period").onchange=$("mask").onchange=contexts;
selectTarget(targets.includes(view())?view():target);contexts();route();
