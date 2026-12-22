"use strict";
const $=id=>document.getElementById(id),db=JSON.parse($("data").textContent);
const years=[1830,1860,1900,1940,1970,2000],targets=["democracy","liberty","freedom"];
const round=v=>v.toFixed(3),pc=v=>(100*v).toFixed(1)+"%",num=v=>v.toLocaleString("en");
const cap=s=>s[0].toUpperCase()+s.slice(1),colors=["#056c66","#a23e20","#355799"];
const table=(heads,rows)=>"<thead><tr>"+heads.map(h=>"<th>"+h+"</th>").join("")+"</tr></thead><tbody>"+rows.map(r=>"<tr>"+r.map((cell,i)=>i?"<td>"+cell+"</td>":"<th>"+cell+"</th>").join("")+"</tr>").join("")+"</tbody>";
function chart(id,y,series,lo,hi){
 const X=a=>50+(a-years[0])*438/170,Y=v=>200-(v-lo)*178/(hi-lo);
 const marked=series.map(([name,values],i)=>'<span class="dot" style="background:'+colors[i]+'"></span>'+name+' <b>'+values[years.indexOf(y)].toFixed(id==="diversity"?2:3)+'</b>').join(" ");
 let svg='<svg viewBox="0 0 531 244" role="img" aria-label="'+id+' by decade">';
 const ticks=id==="cos"?6:5;
 for(let i=0;i<=ticks;i++){
  const v=lo+(hi-lo)*i/ticks;
  svg+='<path d="M40 '+Y(v)+' H505" stroke="#ccd3ca"/><text text-anchor="end" x="32" y="'+(Y(v)+4)+'">'+v.toFixed(hi>1?1:2)+'</text>';
 }
 svg+='<path stroke="#a16622" stroke-dasharray="4 3" d="M'+X(y)+' 12 V208"/>';
 series.forEach(([name,values],i)=>{
  svg+='<polyline stroke="'+colors[i]+'" stroke-width="2.6" fill="none" points="'+years.map((a,j)=>X(a)+","+Y(values[j])).join(" ")+'"/>';
  years.forEach((a,j)=>{svg+='<circle cx="'+X(a)+'" cy="'+Y(values[j])+'" r="'+(a===y?5.5:3.8)+'" stroke="white" fill="'+colors[i]+'"/>'});
 });
 years.forEach((a,i)=>{
  svg+='<g data-year="'+a+'"><title>'+a+'s · '+series.map(([name,v])=>name+' '+round(v[i])).join(' · ')+'</title><rect x="'+(X(a)-29)+'" y="8" height="232" width="58" opacity=".24" fill="transparent"/><text x="'+X(a)+'" text-anchor="middle" y="229">'+a+'</text></g>';
 });
 $(id).innerHTML=svg+'</svg><div class="legend">'+marked+'</div>';
 $(id).onclick=e=>{const g=e.target.closest("[data-year]");if(g){$("year").value=g.dataset.year;show()}};
}
function show(){
 const f=$("frame").value,y=+$("year").value,[a,b]=$("pair").value.split(" ");
 const scope=$("scopeSel").value,k=+$("k").value,mode=$("mode").value;
 const period=r=>r.frame===f&&r.year===y;
 const study=db.design.find(period);
 $("scope").textContent=y+"s · "+num(study.eligible)+" eligible volumes in this search · 1,500 selected per training draw · 200 reserved for testing";
 const select=(collection,check)=>years.map(year=>db[collection].find(r=>r.frame===f&&r.year===year&&check(r)));
 const pairs=select("performance",r=>r.mask==="pair"&&r.target===a&&r.other===b);
 const sims=select("similarity",r=>r.target===a&&r.other===b);
 const d=pairs[years.indexOf(y)],s=sims[years.indexOf(y)];
 chart("auc",y,[["All pages",pairs.map(r=>r.roc)],["Within book",pairs.map(r=>r.book_auc)]],.5,1);
 const links=[["democracy","liberty"],["democracy","freedom"],["liberty","freedom"]].map(([t,u])=>
  [cap(t)+" + "+u,select("similarity",r=>r.target===t&&r.other===u).map(r=>r.cosine)]);
 chart("cos",y,links,0,.60);
 $("readout").textContent=y+"s · "+num(d.hits)+" pages with "+a+" only and "+num(d.pages-d.hits)+" with "+b+" only, relative to this pair. "+d.both_books+" books contribute both kinds. The separate models share an average of "+s.overlap50.toFixed(1)+" top-50 words. Jensen–Shannon divergence is "+round(s.js_bits)+" bits.";
 $("headWords").textContent="Which words distinguish the two in the "+y+"s?";
 $("terms").innerHTML=[[a,b],[b,a]].map(([u,v],i)=>'<div class="card" style="--c:'+colors[i]+'"><h3>Leaning toward '+u+'</h3>'+((db.leaders[[f,y,u,v].join(" ")]||[]).map(r=>'<div class="entry"><span>'+r.word+'</span><b>'+r.draws+'/5</b></div>').join("")||"No nonzero coefficients on this side.")+'</div>').join("");
 $("headSingle").textContent="Predicting each noun in the "+y+"s";
 $("single").innerHTML=table(["Noun","Test pages","Positive rate","AP · hide one","AP · hide all","AUC · hide all"],targets.map(t=>{
  const m=mask=>db.performance.find(r=>period(r)&&r.target===t&&r.mask===mask);
  const h=m("shared");
  return [cap(t),num(h.pages),pc(h.prevalence),round(m("exact").ap),round(h.ap),round(h.roc)];
 }));
 $("transfer").innerHTML=table(["Source → Destination","Positive rate","Transfer AP","Own AP","Transfer AUC","Own AUC"],db.transfer.filter(r=>period(r)&&r.scope===scope).map(r=>[cap(r.source)+" → "+r.target,pc(r.prevalence),round(r.ap),round(r.own_ap),round(r.roc),round(r.own_roc)]));
 const relevant=r=>r.k===k&&r.mode===mode;
 const div=targets.map(t=>[cap(t),select("diversity",r=>relevant(r)&&r.target===t).map(r=>r.effective)]);
 chart("diversity",y,div,1,k);
 const stable=db.stability.find(r=>r.k===k);
 $("stability").innerHTML="<strong>How reproducible are these "+k+" groups?</strong><p>Median adjusted Rand index "+round(stable.ari)+" across 15 pairs of training subsamples. The range is "+round(stable.low)+" to "+round(stable.high)+". A value near 1 means the partitions agree. Zero indicates chance agreement.</p><p>All runs use the same vocabulary and projection. Treat groups cautiously when agreement is low. "+num(stable.omitted_test)+" test pages had no usable projection.</p>";
 $("divStats").innerHTML=table([y+"s","Contributing books","Positive pages","Effective groups","95% interval"],targets.map(t=>{
  const d=db.diversity.find(r=>period(r)&&relevant(r)&&r.target===t);
  return [cap(t),num(d.books),num(d.pages),d.effective.toFixed(2),d.low.toFixed(2)+" – "+d.high.toFixed(2)];
 }));
 $("themeYear").textContent="Vocabulary groups in the "+y+"s";
 const shares=db.shares.filter(r=>period(r)&&relevant(r));
 $("themes").innerHTML=table(["Group",...targets.map(cap),"Distinctive training words"],db.groups.filter(r=>r.k===k).map(g=>[g.group,...targets.map(t=>pc(shares.find(r=>r.group===g.group&&r.target===t).share)),g.terms])).replace(/<td>([0-9.]+%)<\/td>/g,'<td style="--p:$1">$1</td>');
}
for(const id of ["frame","year","pair","mode","k","scopeSel"])$(id).onchange=show;
show();
