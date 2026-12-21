# Generate an inspectable submission script. Run it only in a fresh directory.
source("cluster_resources.R")
r <- democracy_v4_resources()
stopifnot(all(r$cpus==2L),all(r$limit<=r$tasks),!anyDuplicated(r$stage))
job <- function(stage,after=""){
  x <- r[r$stage==stage,]
  stopifnot(nrow(x)==1)
  deps <- if(nzchar(after)) paste0("--dependency=afterok:$",after," --kill-on-invalid-dep=yes ") else ""
  mode <- if(stage=="masked")"conditional" else stage
  sprintf("%s=$(sbatch --parsable -p %s -c%d --mem=%dG -t %d -J d4-%s -o logs/%%x-%%A_%%a.log --array=0-%d%%%d %sv4/job.sh %s)\necho %s $%s",
          stage,x$partition,x$cpus,x$gib,x$minutes,stage,x$tasks-1,x$limit,deps,mode,stage,stage)
}
lines <- c("#!/bin/bash","set -euo pipefail","umask 077",
           "test -s v4/design.csv","test -s v4/context.tsv","test -d frozen/results",
           "test -s prior/v3/methods.R","test -d lib-candidate/LiblineaR",
           "mkdir checks results logs","export APPTAINERENV_V4_MASK=0",
           job("prepare"),job("tree","prepare"),job("linear","prepare"),job("extract"),
           job("pack","extract"),job("conditional","pack"),
           "export APPTAINERENV_V4_MASK=1",job("masked","conditional"))
con <- file("exports/v4-20261221/submit.sh","wb")
writeLines(lines,con)
close(con)
