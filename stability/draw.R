# Run from the project root, using the archived metadata and fixed splits.
root <- "exports/stability-20261220"
meta <- readRDS(list.files("exports/confirm-20261220/archive","^workset_meta_",full.names=TRUE))
old <- read.delim("exports/confirm-20261220/results/draw.tsv",colClasses="character")
pilot <- read.delim("exports/pilot-20261220/results/draw.tsv",colClasses="character")
held <- old[old$role!="train",]
years <- c(1860,1940,1990)
set.seed(20261222)
x <- data.frame(period=meta$period,htid=meta$htid,bib=as.character(meta$ht_bib_key))
x <- subset(x,period %in% years & !is.na(bib) & nzchar(bib) &
            !bib %in% c(held$bib,pilot$bib) & !htid %in% c(held$htid,pilot$htid))
# Assign rare cross-period records to their earliest eligible decade.
x <- x[order(x$period),]
x <- x[x$period==x$period[match(x$bib,x$bib)],]
all <- members <- list()
for (year in years) {
  frame <- x[x$period==year,]
  message(year," eligible keys ",length(unique(frame$bib)))
  draws <- lapply(1:5,function(i){
    rows <- frame[sample.int(nrow(frame)),]
    rows <- rows[!duplicated(rows$bib),]
    data.frame(rows[sample.int(nrow(rows),3000),],rep=i,position=1:3000)
  })
  b <- do.call(rbind,draws)
  members[[as.character(year)]] <- b
  train <- unique(b[c("period","htid","bib")])
  h <- held[held$period==year,c("period","htid","bib","role")]
  d <- rbind(transform(train,role="train"),h)
  d$shard <- (seq_len(nrow(d))-1L) %% 16L
  all[[as.character(year)]] <- d
}
a <- do.call(rbind,all)
m <- do.call(rbind,members)
stopifnot(nrow(m)==45000,!anyDuplicated(m[c("period","rep","bib")]),
          !anyDuplicated(a$htid),!any(m$bib %in% c(held$bib,pilot$bib)),
          !any(m$htid %in% c(held$htid,pilot$htid)))
print(table(a$period,a$role))
for (name in c("draw","members")) {
  path <- file.path(root,paste0(name,".tsv"))
  stopifnot(!file.exists(path))
  write.table(if(name=="draw") a else m,path,sep="\t",quote=FALSE,row.names=FALSE)
}
