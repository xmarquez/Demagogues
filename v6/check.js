const assert=require("node:assert/strict"),fs=require("node:fs");
const html=fs.readFileSync("data/v6_20261222/index.html","utf8");
const data=html.match(/<script type="application\/json" id="data">([\s\S]*?)<\/script>/)[1];
const payload=JSON.parse(data);
assert(!/(__DATA__|__STYLE__|__SCRIPT__|<script src=|\/nfs\/scratch|\bhtid\b|"bib")/.test(html));
const nodes={data:{textContent:data}};
const values={frame:"union",year:1830,pair:"liberty freedom",k:6,mode:"books",scopeSel:"all"};
for(const [name,value] of Object.entries(values))nodes[name]={value};
global.document={getElementById:id=>{
 assert(html.includes('id="'+id+'"'),id);
 return nodes[id]??={};
}};
eval(html.match(/<script>([\s\S]*?)<\/script>/)[1]);
let count=0;
for(const m of payload.performance.filter(r=>r.mask==="pair")){
 for(const k of [6,10,14])for(const mode of ["pages","books"])for(const scope of ["all","source_absent"]){
   nodes.frame.value=m.frame;
   nodes.year.value=m.year;
   nodes.pair.value=m.target+" "+m.other;
   nodes.mode.value=mode;
   nodes.k.value=k;
   nodes.scopeSel.value=scope;
   nodes.year.onchange();
   for(const key of ["auc","cos","diversity","divStats","single","terms","transfer","themes","stability"]){
     assert(nodes[key].innerHTML.length>25);
     assert(!/undefined|NaN|Infinity|null/.test(nodes[key].innerHTML));
   }
   assert(nodes.auc.innerHTML.includes(m.roc.toFixed(3)));
   assert(payload.similarity.every(r=>r.cosine>=0&&r.cosine<=.60));
   for(const r of payload.similarity.filter(r=>r.frame===m.frame&&r.year===m.year))assert(nodes.cos.innerHTML.includes(r.cosine.toFixed(3)));
   assert(nodes.auc.innerHTML.includes(m.book_auc.toFixed(3)));
   assert.equal(nodes.themes.innerHTML.split("<tr>").length,k+2);
   assert.equal(nodes.transfer.innerHTML.split("<tr>").length,8);
   const m1=payload.transfer.find(x=>x.frame===m.frame&&x.year===m.year&&x.scope===scope);
   assert(nodes.transfer.innerHTML.includes(m1.ap.toFixed(3)));
   count++;
 }
}
nodes.cos.onclick({target:{closest:()=>({dataset:{year:"1830"}})}});
assert(nodes.readout.textContent.includes("1830s"));
console.log("Verified",count,"combinations and decade navigation.");
