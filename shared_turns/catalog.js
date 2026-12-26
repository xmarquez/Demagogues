// Stream the frozen catalogue once. Store only format, US government status and date privately.
const fs = require("node:fs"), zlib = require("node:zlib"), path = require("node:path")
const assert = require("node:assert/strict")
const wanted = new Map()
for (const y of [1900,1910,1920,1930,1940,1950]) {
  const run = [1900,1940].includes(y) ? "v6-20261222" : "shared20-20261222"
  const rows = fs.readFileSync(`exports/${run}/design/${y}/draw.tsv`,"utf8").trim().split(/\r?\n/)
  for (const row of rows.slice(1)) {
    const [period,h,bib] = row.split("\t")
    assert.equal(Number(period),y)
    assert(!wanted.has(h))
    wanted.set(h,{y,bib})
  }
}
const base = process.env.RESEARCH_DATA_ROOT || "D:/ResearchData"
const input = process.argv[2] || path.join(base,"corpora/hathi/raw-hathifiles/hathi_full_20230101.txt.gz")
const out = "exports/shared-turns"
fs.mkdirSync(out,{recursive:true})
const lines = ["htid\tyear\tformat\tgov"]
function accept(row) {
  const h = row.slice(0,row.indexOf("\t"))
  const entry = wanted.get(h)
  if (!entry) return
  const f = row.split("\t").map(x=>x.trim())
  assert.equal(f[3],entry.bib)
  assert.equal(Math.floor(Number(f[16])/10)*10,entry.y)
  assert.equal(f[18],"eng")
  assert(!entry.seen)
  entry.seen = true
  lines.push([h,f[16],f[19],f[15]].join("\t"))
}
async function run(){
  const gz = zlib.createGunzip({chunkSize: 262144})
  const stream = fs.createReadStream(input,{highWaterMark:262144}).pipe(gz).setEncoding("utf8")
  let rest = ""
  for await (const chunk of stream) {
    const rows = (rest+chunk).split("\n")
    rest = rows.pop()
    for (const row of rows) accept(row)
  }
  if(rest) accept(rest)
  assert.equal(lines.length,wanted.size+1)
  fs.writeFileSync(out+"/catalog.tsv",lines.join("\n")+"\n")
  console.log("Matched",wanted.size,"volumes")
}
run().catch(err=>{console.error(err);process.exitCode=1})
