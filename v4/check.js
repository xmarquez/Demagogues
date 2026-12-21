// Offline functional checks against the exact script and payload distributed to readers.
const fs=require("fs"),assert=require("node:assert/strict");
const html=fs.readFileSync(process.argv[2]||"data/v4_20261221/index.html","utf8");
const json=html.match(/<script type="application\/json" id="data">([\s\S]+?)<\/script>/)[1];
const state=JSON.parse(json);
const nodes={data:{textContent:json},metric:{value:"ap"},pos:{value:"all"},colour:{value:"support"},rows:{value:"decade"},mask:{value:"exact"}};
global.document={getElementById:id=>nodes[id]??={value:"",innerHTML:"",add(){},scrollIntoView(){}},
  documentElement:{style:{setProperty(){}}},querySelectorAll:()=>[]};
global.window={};global.location={hash:""};global.Option=class{};
const code=html.match(/<script>([\s\S]+?)<\/script>/)[1];
eval(code);
const clean=x=>assert(!/NaN|undefined|Infinity/.test(x));
let activeTarget="democracy";
for(const x of state.models){
  if(x.target && x.target!==activeTarget){
    activeTarget=x.target;
    nodes.targetButtons.onclick({target:{dataset:{outcome:activeTarget}}});
    assert.equal(nodes.headline.textContent,activeTarget);
    assert(!nodes.across.hidden);
  }
  nodes.year.value=x.year;nodes.reader.value=x.tag;
  nodes.year.onchange();
  assert(nodes.scores.innerHTML.includes(x.ap.toFixed(3)));
  assert(nodes.assocTitle.textContent.includes(x.year+"s"));
  if(x.target){
    assert(nodes.sample.innerHTML.includes(x.target));
    const names=state.words[[x.target,x.year,x.tag,"all"].join(" ")][0];
    assert(!names.includes(x.target));
    assert(nodes.lists.innerHTML.includes('data-word="'+names[0]+'"'));
    const series=state.models.filter(m=>m.target===x.target&&m.tag===x.tag);
    assert.equal(nodes.gapLegend.hidden,series.length===32);
    if(series.length!==32)assert(nodes.heat.innerHTML.includes("gap"));
    if(!nodes.across.hidden) clean(nodes.comparison.innerHTML);
  }
  clean(nodes.heat.innerHTML+nodes.plot.innerHTML+nodes.sample.innerHTML+nodes.lists.innerHTML);
}
if(activeTarget!=="democracy"){
 const list=state.models.filter(x=>x.target===activeTarget&&x.tag==="elastic");
 const first=String(list[0].year),last=String(list.at(-1).year);
 nodes.plot.onclick({target:{closest:()=>({dataset:{year:first}})}});
 assert.equal(+nodes.year.value,+first);
 nodes.heat.onclick({target:{dataset:{year:last}}});
 assert.equal(+nodes.year.value,+last);
 if(html.includes('id="pairs"')){
  clean(nodes.pairs.innerHTML);
  assert.equal((nodes.pairs.innerHTML.match(/data-jump=/g)||[]).length,state.models.length/2);
  nodes.pairs.onclick({target:{dataset:{jump:"liberty",predictor:"freedom",column:"1830"}}});
  assert.equal(nodes.headline.textContent,"liberty");
  assert.equal(+nodes.year.value,1830);
  assert(nodes.pins.innerHTML.includes("freedom"));
  nodes.targetButtons.onclick({target:{dataset:{outcome:activeTarget}}});
 }
}
for(const value of ["f1","roc","loss","ap"]){
 nodes.metric.value=value;nodes.metric.onchange();clean(nodes.plot.innerHTML+nodes.scores.innerHTML);
}
for(const value of ["nn","jj","vb","all"]) for(const mode of ["peaks","consistent","decade"]){
 nodes.pos.value=value;nodes.rows.value=mode;nodes.colour.value="mass";nodes.pos.onchange();
 clean(nodes.heat.innerHTML+nodes.lists.innerHTML);
}
document.getElementById("search").value="government";nodes.query.onsubmit({preventDefault(){}});
assert(nodes.pins.innerHTML.includes("government"));
if(activeTarget!=="democracy"){
 location.hash="#view-contexts";window.onhashchange();
 assert.equal(nodes.headline.textContent,"democracy");
 location.hash="#view-atlas";window.onhashchange();
 assert.equal(nodes.headline.textContent,activeTarget);
}
for(const x of state.context){
 nodes.period.value=x.year;nodes.condition.value=x.term;nodes.mask.value=x.mask;nodes.condition.onchange();
 assert(!nodes.caseBody.hidden);
 assert(nodes.caseScores.innerHTML.includes(x.ap.toFixed(3)));
 clean(nodes.clists.innerHTML+nodes.ctable.innerHTML+nodes.caseScores.innerHTML);
}
nodes.period.value=1860;nodes.condition.value="marx";nodes.condition.onchange();
assert(nodes.caseBody.hidden);assert(nodes.caseInfo.textContent.includes("two records"));
console.log("Reader rows checked",state.models.length,"conditional scores checked",state.context.length);
