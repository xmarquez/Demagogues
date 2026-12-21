# Usage on the local machine: Rscript v3/schedule.R
source("cluster_resources.R")
r <- democracy_v3_resources()
root <- "exports/v3-20261220"
stopifnot(all(r$cpus==2L),all(r$limit<=r$tasks),!anyDuplicated(r$stage))
command <- function(stage,after=""){
  j <- r[r$stage==stage,]
  stopifnot(nrow(j)==1)
  dependency <- if(nzchar(after)) paste0("--dependency=afterok:$",after," --kill-on-invalid-dep=yes ") else ""
  sprintf("sbatch --parsable -p %s -c%d --mem=%dG -t %d -J v3-%s -o logs/%%x-%%A_%%a.log --array=0-%d%%%d %sv3/job.sh %s",
          j$partition,j$cpus,j$gib,j$minutes,stage,j$tasks-1,j$limit,dependency,stage)
}
chain <- function(id,...) paste0(id,"=$(",command(...),")\necho $",id)
header <- c("#!/bin/bash","set -euo pipefail","umask 077","test -d frozen/results","test -s reserve.tsv",
            "test -d lib-candidate/LiblineaR","mkdir -p logs checks results")
write_script <- function(name,lines){
  con <- file(file.path(root,name),"wb")
  on.exit(close(con))
  writeLines(c(header,lines),con)
}
write_script("screen.sh",c('test ! -e checks/input-1860-0.rds',chain("f","fresh"),chain("m","matrix","f"),
                           chain("p","prepare","m"),command("census"),command("screenS","p"),command("screenX","p")))
write_script("assess.sh",c("test -s v3/winner.txt","test -s v3/svm.csv",
                           "test ! -e checks/linear-00.rds",command("linear"),command("trees")))
