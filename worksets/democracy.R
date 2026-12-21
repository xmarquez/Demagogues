# Export only frozen objects from the July archive, never the active store.
base <- "prior/snapshot/archive"
obj <- list.files(base,"^workset_feature_democracy_.*1700_2010_10_",full.names=TRUE)
meta <- list.files(base,"^workset_meta_workset_feature_democracy_.*1700_2010_10_corpus_hathi_all$",full.names=TRUE)
stopifnot(length(obj)==32,length(meta)==1)
years <- seq(1700,2010,10)
seen <- integer()
for (path in obj) {
  x <- readRDS(path)
  y <- unique(x$period)
  stopifnot(length(y)==1, y %in% years, !y %in% seen,
            !anyDuplicated(x$htid), all(x$n>0),!anyNA(x$htid))
  seen <- c(seen,y)
  file <- paste0("raw/democracy-",y,".tsv.gz")
  out <- gzfile(paste0(file,".part"),"wt")
  write.table(as.data.frame(x)[c("htid","n")],out,sep="\t",quote=FALSE,row.names=FALSE,col.names=FALSE)
  close(out)
  stopifnot(file.rename(paste0(file,".part"),file))
}
x <- readRDS(meta)
stopifnot(setequal(seen,years),nrow(x)==1560224,!anyDuplicated(x$htid))
writeLines(x$htid,"state/july.ids")
cat("July catalogue-filtered records:",nrow(x),"\n")
