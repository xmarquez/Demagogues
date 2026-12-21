# Independent release checks on the exported tables and standalone site.
if(.Platform$OS.type=="windows")invisible(Sys.setlocale("LC_CTYPE",".UTF-8"))
folder <- "data/v4_20261221"
load_csv <- function(name)read.csv(file.path(folder,paste0(name,".csv")),fileEncoding="UTF-8",na.strings="")
s <- load_csv("scores")
a <- load_csv("performance")
r <- load_csv("rankings")
u <- load_csv("support")
p <- load_csv("design")
e <- load_csv("conditional")
f <- load_csv("masked")
stopifnot(nrow(a)==128,all(table(s$year,s$tag)==5),!anyDuplicated(s[c("year","tag","draw")]),
          all(s$positive>0 & s$test_pages>s$positive),
          all(s$ap>=0 & s$ap<=1 & s$f1>=0 & s$f1<=1),all(is.finite(s$loss)),
          nrow(unique(a[c("year","test_n","pages","hits")]))==32,sum(a$cap==3000)==76)
for(i in seq_len(nrow(a))){
  m <- a[i,]
  d <- s[s$year==m$year & s$tag==m$tag,]
  stopifnot(abs(mean(d$ap)-m$ap)<1e-10,abs(min(d$ap)-m$ap_min)<1e-10,
            abs(max(d$ap)-m$ap_max)<1e-10)
}
keys <- c("year","tag","pos","word")
stopifnot(!anyDuplicated(r[c(keys,"draw")]),!anyDuplicated(u[keys]),
          all(r$rank %in% 1:50),all(r$mass>0 & r$mass<=1),
          all(u$draws %in% 1:5),!any(u$word=="democracy"),
          sum(u$draws)==nrow(r),abs(sum(u$mass)*5-sum(r$mass))<1e-7)
stopifnot(nrow(p)==180,sum(!p$supported)==3,nrow(e)==236,nrow(f)==236,
          all(p$term[!p$supported]=="marx"),all(p$year[!p$supported]==1860))
same <- c("year","term","method","train_pos","train_neg","cal_pos","test_pos","test_pages","test_records","positive_records")
stopifnot(identical(e[same],f[same]),all(e$features>=f$features))
for(d in list(e,f)){
  j <- subset(d,method=="pooled")
  i <- match(paste(d$year,d$term),paste(j$year,j$term))
  stopifnot(all(d$bootstrap==250),all(d$code==0),all(d$lo<=d$hi),
            all(abs(d$delta-(d$ap-j$ap[i]))<1e-10),all(d$test_pos>=20),
            all(d$positive_records>=10),all(d$train_pos>=100))
}
html <- readLines(file.path(folder,"index.html"),encoding="UTF-8")
stopifnot(!any(grepl("(__STYLE__|__SCRIPT__|__DATA__|<script src=|\"htid\"|/nfs/scratch/)",html)))
cat("Verified all evaluations, term tables, assessment splits, paired comparisons and offline packaging.\n")
