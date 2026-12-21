# Reconcile the archived Solr lists, sampled books and roles independently of the fits.
# Run after report.R. The optional final argument requires every workset.
final <- identical(commandArgs(TRUE),"final")
root <- "exports/v5-20261221"
out <- "data/v5_20261221"
plan <- read.csv(file.path(out,"coverage.csv"))
key <- paste(plan$target,plan$year,sep="-")
if(final) stopifnot(setequal(key,as.vector(outer(c("liberty","freedom"),seq(1700,2010,10),paste,sep="-"))))
stopifnot(!anyDuplicated(key))
read_ids <- function(folder,k){
  con <- gzfile(file.path(root,folder,paste0(k,".tsv.gz")),"rt")
  on.exit(close(con))
  lines <- readLines(con)
  h <- sub("\\t.*$","",lines)
  n <- as.integer(sub("^.*\\t","",lines))
  stopifnot(length(h)>0,!anyDuplicated(h),all(n>0),all(paste(h,n,sep="\t")==lines))
  list(h=h,n=n)
}
audit <- function(k){
  p <- plan[match(k,key),]
  s <- read_ids("raw",k)
  z <- read_ids("lists",k)
  a <- read.delim(file.path(root,"design",k,"draw.tsv"),colClasses="character",quote="",na.strings=NULL)
  source <- file.path(root,paste0(k,".tsv.gz"))
  if(file.exists(source))stopifnot(identical(s,read_ids("",k)))
  stopifnot(length(s$h)==p$raw,length(z$h)>=p$eligible,
            identical(z$n,s$n[match(z$h,s$h)]),all(a$htid %in% z$h),
            !anyNA(a$bib),all(nzchar(a$bib)),!anyDuplicated(a$htid),
            nrow(a)==p$train_union+p$test+p$calibrate,
            all(a$role%in%c("train","calibrate","test")))
  data.frame(a[c("htid","bib","role")],target=p$target,year=p$year)
}
books <- do.call(rbind,lapply(key,audit))
stopifnot(!anyDuplicated(books[c("target","htid")]),!anyDuplicated(unique(books[c("target","bib","role","year")])[c("target","bib")]))
cat("Verified",length(key),"lists and",nrow(books),"selections across",length(unique(books$htid)),"distinct HTIDs.\n")
x <- subset(books,target=="liberty")
y <- subset(books,target=="freedom")
common <- intersect(x$year,y$year)
overlap <- do.call(rbind,lapply(sort(common),function(i){
  l <- x[x$year==i,]
  f <- y[y$year==i,]
  data.frame(year=i,liberty_selected=nrow(l),freedom_selected=nrow(f),
             both_selected=sum(l$htid %in% f$htid),
             both_test=sum(l$htid[l$role=="test"] %in% f$htid[f$role=="test"]),
             common_bibs=length(intersect(l$bib,f$bib)))
}))
print(colSums(overlap[-1]))
write.csv(overlap,file.path(out,"overlap.csv"),row.names=FALSE)
if(final){
  ledger <- file.path(root,"state","recovery")
  expected <- c(b=9705L,c=10268L,d=19126L,e=55235L,f=54396L)
  transfers <- do.call(rbind,lapply(names(expected),function(group){
    q <- read.delim(file.path(ledger,paste0(group,".tsv")),header=FALSE,
                    col.names=c("htid","bytes","digest"),colClasses="character",quote="",na.strings=NULL)
    slices <- readLines(file.path(root,"state",group,"requested"))
    a <- books[paste(books$target,books$year,sep="-") %in% slices,]
    stopifnot(nrow(q)==expected[[group]],all(q$htid %in% a$htid),all(grepl("^[0-9a-f]{64}$",q$digest)))
    q
  }))
  stopifnot(!anyDuplicated(transfers$htid),all(as.numeric(transfers$bytes)>0),
            sum(as.numeric(transfers$bytes))==24341064477)
  message("Verified ",nrow(transfers)," transfer entries against the selected groups.")
}
