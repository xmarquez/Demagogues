"""Read sacct for this run only. Weight stage efficiencies by allocated CPU time."""
from collections import Counter, defaultdict
import csv, os, re, subprocess, sys

ids = [line.split()[2] for line in open("state/jobs")]
raw = subprocess.check_output(["sacct", "-nP", "-j", ",".join(ids),
    "--format=JobID,JobName,State,ElapsedRaw,AllocCPUS,TotalCPU,MaxRSS"], universal_newlines=True)
data = [line.split("|") for line in raw.splitlines() if line]
rss = {i.split(".")[0]: r for i, j, t, s, c, u, r in data if i.endswith(".batch")}
stats = defaultdict(list)
def hours(cpu):
    parts = cpu.split("-")
    secs = sum(float(v)*60**k for k,v in enumerate(reversed(parts[-1].split(":"))))
    return secs/3600 + (24*int(parts[0]) if len(parts)>1 else 0)

for i,j,t,s,c,u,r in data:
    if "." in i or not j.startswith("s20-"):
        continue
    if t in ("RUNNING", "PENDING", "COMPLETING"):
        continue
    peak = rss.get(i,"")
    gb = float(peak[:-1])*{"K":1024**-2,"M":1/1024,"G":1,"T":1024}[peak[-1]] if peak else 0
    stats[j,t].append((int(s)*int(c)/3600, hours(u), gb))
    if t!="COMPLETED": print("Check", i,j,t,file=sys.stderr)
out = csv.writer(sys.stdout, lineterminator="\n")
out.writerow(["stage","state","jobs","allocated_hours","used_hours","efficiency_pct","max_sampled_gib"])
for (name,state),ls in sorted(stats.items()):
    reserved, used, peak = zip(*ls)
    out.writerow([name,state,len(ls),round(sum(reserved),4),round(sum(used),4),
                  round(100*sum(used)/sum(reserved),2) if sum(reserved) else "",round(max(peak),3)])
