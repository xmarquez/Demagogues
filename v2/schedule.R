# Generate an inspectable Slurm submission file for a fresh staged run.
source("cluster_resources.R")
res <- democracy_v2_resources()
root <- "exports/v2-20261220"
plan <- read.csv(file.path(root,"design/plan.csv"))
tasks <- read.csv(file.path(root,"design/tasks.csv"))
groups <- list(seq(1700,1730,10),seq(1740,1770,10),c(1810,1800,1790,1780),
               c(1820,1830),c(1840,1850),c(1870,1880),c(1890,1900),
               c(1910,1920),c(1930,1950),c(1960,1970),c(1980,2000,2010))
stopifnot(setequal(unlist(groups),plan$year[!plan$anchor]),!anyDuplicated(unlist(groups)),
          nrow(tasks)*2==sum(plan$shards))
job <- function(name,mem) sprintf(
  "sbatch --parsable -p %s -c%d --mem=%dG -t %d -J %s -o logs/%%x-%%A_%%a.log",
  res$partition,res$cpus,mem,res$minutes,name)
array <- function(x) paste(x,collapse=",")
after <- "--dependency=afterok:$m --kill-on-invalid-dep=yes"
lines <- c("#!/bin/bash","set -eu","umask 077","test -d anchor/results",
           "mkdir -p results stores logs",
           sprintf("b=$(%s --array=0-%d%%%d slurm/v2.sh extract)",
                   job("v2-books",res$extract_gib),nrow(tasks)-1,res$concurrent),
           'echo "Extraction $b"',
           paste(job("v2-anchor",res$benchmark_gib),paste0("--array=",array(plan$year[plan$anchor])),
                 "slurm/v2.sh run"))
for (i in seq_along(groups)) {
  ys <- groups[[i]]
  lines <- c(lines,sprintf(
    "m=$(%s --dependency=afterok:$b --kill-on-invalid-dep=yes --wrap='set -eu; umask 077; python3 -B -m v2.matrices %s')",
    job(paste0("v2-mat",i),res$matrix_gib),paste(ys,collapse=" ")),
    'echo "Matrix $m"',
    sprintf("%s %s --array=%s slurm/v2.sh run",job(paste0("v2-fit",i),res$fit_gib),after,array(ys)))
  if(any(ys>=1850)) lines <- c(lines,sprintf("%s %s --array=%s slurm/v2.sh control",
    job(paste0("v2-ctrl",i),res$fit_gib),after,array(ys[ys>=1850])))
}
con <- file(file.path(root,"submit.sh"),"wb")
writeLines(lines,con)
close(con)
