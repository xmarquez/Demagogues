# Freeze one volume per bibliographic record across the study.
set.seed(20261221)
years <- sort(c(seq(1800,2000,20),1830,1990))
files <- list.files("previous/snapshot/archive", "^workset_meta_workset_feature_democracy_.*1700_2010_10_corpus_hathi_all$", full.names=TRUE)
stopifnot(length(files)==1, !file.exists("results/draw.tsv"))
meta <- readRDS(files)
old <- read.delim("previous/results/draw.tsv", colClasses="character")
x <- data.frame(period=meta$period, htid=meta$htid, bib=as.character(meta$ht_bib_key),
                place=as.character(meta$pub_place), format=as.character(meta$bib_fmt))
x <- subset(x, period %in% years & !is.na(bib) & nzchar(bib) & !(bib %in% old$bib) & !(htid %in% old$htid))
# Earlier periods have fewer records. Reserve them first.
used <- character()
draw <- list()
for (y in years) {
  part <- x[x$period==y & !(x$bib %in% used), ]
  part <- part[sample.int(nrow(part)),]
  part <- part[!duplicated(part$bib),]
  part <- part[sample.int(nrow(part)),]
  train <- if (y==1800) 800L else if (y<=1830) 1800L else 3000L
  stopifnot(nrow(part)>=train+320L)
  rows <- head(part, train+320L)
  rows$role <- rep(c("test","calibrate","train"), c(200L,120L,train))
  rows$shard <- (seq_len(nrow(rows))-1L) %% 8L
  used <- c(used,rows$bib)
  draw[[as.character(y)]] <- rows
}
d <- do.call(rbind,draw)
source("R/pilot_validation.R")
check_book_roles(d)
stopifnot(!anyDuplicated(d$bib), !any(d$bib %in% old$bib), !any(d$htid %in% old$htid))
print(table(d$period,d$role))
print(table(d$format))
print(head(sort(table(d$place),decreasing=TRUE),20))
write.table(d,"results/draw.tsv",sep="\t",quote=FALSE,row.names=FALSE)
