# Reserve previously unseen bibliography keys before tuning any model.
set.seed(20261227)
years <- c(1860,1900,1920,1940,1970,1990)
previous <- c(list.files("exports/v2-20261220/design","^draw-.*tsv$",full.names=TRUE),
              file.path("exports",c("pilot-20261220","confirm-20261220"),"results/draw.tsv"))
stopifnot(length(previous)==34)
seen <- do.call(rbind,lapply(previous,function(path)
  read.delim(path,colClasses="character")[c("htid","bib")]))
meta <- readRDS(list.files("exports/confirm-20261220/archive","^workset_meta_",full.names=TRUE))
d <- data.frame(period=as.integer(meta$period),htid=meta$htid,bib=as.character(meta$ht_bib_key))
d <- subset(d,period %in% years & !is.na(bib) & nzchar(bib) & !bib %in% seen$bib)
d <- d[sample.int(nrow(d)),]
d <- d[!duplicated(d$bib),]
print(table(d$period))
stopifnot(all(table(d$period)>=200),setequal(d$period,years),!any(d$htid %in% seen$htid))
new <- do.call(rbind,lapply(years,function(y) head(d[d$period==y,],200)))
new$role <- "fresh"
new$shard <- (seq_len(nrow(new))-1) %% 4
stopifnot(!anyDuplicated(new$htid),!anyDuplicated(new$bib),nrow(new)==1200)
write.table(new,"exports/v3-20261220/reserve.tsv",quote=FALSE,sep="\t",row.names=FALSE)
