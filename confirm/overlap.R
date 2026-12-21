# Compare valid side exports with the July universe and cached paths. No SOLR calls.
source("confirm/workset.R")
root <- commandArgs(TRUE)[1]
old <- commandArgs(TRUE)[2]
files <- list.files(file.path(root,"archive"),"^workset_meta_workset_feature_democracy_.*1700_2010_10_corpus_hathi_all$",full.names=TRUE)
stopifnot(length(files)==1L)
d <- readRDS(files)
paths <- readLines(file.path(old,"local.paths.gz"),encoding="UTF-8")
cached <- unique(chartr("+=,",":/.",sub("[.]json[.]bz2$","",sub("^.*/","",paths))))
stopifnot(length(cached)==1561719L,length(unique(d$htid))==1560224L)
control <- get_rollup("democracy",1790,root,file.path(root,"solr-control.txt"))
s <- get_rollup("suffrage",1830,root,file.path(root,"solr-suffrage.txt"))
terms <- c("suffrage","equality")
sets <- lapply(terms,function(term) get_rollup(term,1830:1839,root,file.path(root,paste0(term,"-1830s.json"))))
stopifnot(all(s$htid %in% sets[[1]]$htid))
both <- length(intersect(sets[[1]]$htid,sets[[2]]$htid))
res <- do.call(rbind,lapply(seq_along(sets),function(i) {
  v <- sets[[i]]
  in_work <- v$htid %in% d$htid
  in_cache <- v$htid %in% cached
  data.frame(term=terms[i],query_start=1830,query_end=1839,volumes=nrow(v),matches=sum(v$n),
             july_overlap=sum(in_work),original_cache=sum(in_cache),
             missing_after_supplement=sum(!in_work & !in_cache),shared_by_terms=both)
}))
union_ids <- union(sets[[1]]$htid,sets[[2]]$htid)
print(c(distinct=length(union_ids),missing=sum(!union_ids %in% d$htid & !union_ids %in% cached)))
for (i in seq_along(sets)) {
  v <- sets[[i]]
  tab <- data.frame(htid=v$htid,pages=v$n,july=v$htid %in% d$htid,
                    available=v$htid %in% d$htid | v$htid %in% cached)
  write.csv(tab,file.path(root,paste0(terms[i],"-1830s.csv")),row.names=FALSE)
}
print(res)
write.csv(res,file.path(root,"summary/worksets.csv"),row.names=FALSE)
