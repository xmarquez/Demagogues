suppressPackageStartupMessages({
  library(Matrix)
  library(quanteda)
})
source("R/dfm_functions.R")
source("R/pilot_validation.R")
source("pilot/read.R")

load_draw <- function(year) {
  draw <- read.delim("results/draw.tsv", colClasses="character")
  old <- read.delim("previous/results/draw.tsv", colClasses="character")
  check_book_roles(draw)
  stopifnot(!anyDuplicated(draw$bib), !any(draw$htid %in% old$htid), !any(draw$bib %in% old$bib))
  draw <- draw[draw$period == year, ]
  audit <- do.call(rbind, lapply(0:7, function(i) {
    read.delim(sprintf("results/shard-%02d-%s.tsv",i,year), header=FALSE,
               col.names=c("htid","eligible","positive","emitted"))
  }))
  stopifnot(!anyDuplicated(audit$htid),setequal(draw$htid,audit$htid))
  d <- read_period(year,draw)
  a <- audit[match(draw$htid,audit$htid),]
  stopifnot(!anyDuplicated(d$rows[c("htid","seq")]),
            identical(tabulate(match(d$rows$htid,draw$htid),nrow(draw)),a$emitted))
  d$draw <- cbind(draw, a[-1])
  d
}

pair_jobs <- function(tasks, fun) {
  values <- parallel::mclapply(tasks, fun, mc.cores=2L, mc.preschedule=FALSE)
  if (any(vapply(values,function(v) is.null(v) || inherits(v,"try-error"),logical(1)))) {
    stop("Child task failed. Inspect Slurm log.")
  }
  values
}

memory_log <- function() {
  print(grep("^Vm(Peak|HWM)", readLines("/proc/self/status"),value=TRUE))
}

# Exact weighted AP. Count pages at each positive score threshold, keeping
# ties together. Collapse all intermediate negatives into the next threshold.
book_ap <- function(y,p,book,weights) {
  stopifnot(is.logical(y), any(y), all(is.finite(p)), !anyNA(book),
            max(book)<=nrow(weights), length(y)==length(p), length(y)==length(book))
  cut <- sort(unique(p[y]))
  bin <- findInterval(p,cut)
  hit <- length(cut)+1L-bin
  counts <- function(keep) {
    m <- sparseMatrix(i=hit[keep],j=book[keep],x=1,dims=c(length(cut),nrow(weights)))
    as.matrix(m %*% weights)
  }
  pos <- counts(y)
  all <- counts(bin>0)
  vapply(seq_len(ncol(weights)),function(i) {
    tp <- pos[,i]
    sum(tp*cumsum(tp)/pmax(1,cumsum(all[,i]))) / sum(tp)
  },numeric(1))
}
