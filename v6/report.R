if(.Platform$OS.type=="windows")invisible(Sys.setlocale("LC_CTYPE",".UTF-8"))
suppressPackageStartupMessages(library(dplyr))
source("v6/shared.R")
source("v6/audit.R")
files <- list.files(file.path(base6,"results"),"^fit-.*[.]rds$",full.names=TRUE)
stopifnot(length(files)==90)
runs <- lapply(files,readRDS)
pull6 <- function(name)bind_rows(lapply(runs,function(z)data.frame(year=z$year,frame=z$frame,draw=z$draw,z[[name]])))
m <- pull6("metrics")
t <- pull6("transfer")
r <- pull6("ranks")
s <- pull6("similarities")
p <- pull6("patterns")
z <- readRDS(file.path(base6,"results","context.rds"))
intervals <- file.path(base6,"results","intervals.rds")
if(file.exists(intervals))z <- readRDS(intervals)
stopifnot(nrow(z$diversity)==324,length(z$diversity$low)==324,all(z$diversity$low<=z$diversity$high))
stopifnot(nrow(m)==810,nrow(t)==1080,nrow(s)==270,nrow(p)==720,
          !anyDuplicated(m[c("year","frame","draw","target","other","mask")]),
          !anyDuplicated(t[c("year","frame","draw","source","target","scope")]),
          all(m$converged),all(m$features<=30000),all(m$hits>0 & m$hits<m$pages),
          all(is.finite(m$loss)),all(is.finite(m$book_auc)),all(m$ap>=0&m$ap<=1),
          all(s$js_bits>=0&s$js_bits<=1),all(s$cosine>=0&s$cosine<=1),
          all(r$word!=r$target),!any(r$word[r$mask!="exact"]%in%terms6),
          !anyDuplicated(r[c("year","frame","draw","target","other","mask","word")]),
          all(r$mass>0&r$mass<=1),all(r$rank>=1&r$rank<=50))
stopifnot(nrow(unique(p[c("year","frame","pattern","pages")]))==144)
pp <- subset(p,draw==1,select=-draw)
for(y in years)for(f in frames){
  pat <- subset(pp,year==y & frame==f)
  yy <- labels(pat$pattern)
  a <- subset(m,year==y & frame==f)
  stopifnot(nrow(a)==45,all(table(a$draw)==9),
     nrow(unique(a[a$mask!="pair",c("test_books","pages","cal_pages")]))==1,
     nrow(unique(a[a$mask!="pair",c("draw","train_pages","train_books")]))==5)
  for(i in seq_len(nrow(a))){
    q <- a[i,]
    ok <- if(q$mask=="pair")xor(yy[,q$target],yy[,q$other]) else rep(TRUE,8)
    stopifnot(q$pages==sum(pat$pages[ok]),q$hits==sum(pat$pages[ok&yy[,q$target]]))
  }
  for(u in terms6)for(v in setdiff(terms6,u)){
    a1 <- subset(a,mask=="shared"&target==v)
    for(mode in c("all","source_absent")){
      b <- subset(t,year==y & frame==f & source==u & target==v & scope==mode)
      ok <- if(mode=="all")rep(TRUE,8) else !yy[,u]
      stopifnot(nrow(b)==5,all(b$pages==sum(pat$pages[ok])),all(b$hits==sum(pat$pages[ok&yy[,v]])))
      if(mode=="all")stopifnot(max(abs(b$own_ap-a1$ap[match(b$draw,a1$draw)]))<1e-8)
    }
  }
}
totals <- z$shares |> group_by(year,frame,target,mode,k) |> summarise(s=sum(share),.groups="drop")
stopifnot(nrow(totals)==324,all(abs(totals$s-1)<1e-8),all(is.finite(z$stability$ari)),
          all(z$diversity$effective>=1 & z$diversity$effective<=z$diversity$k))
a <- inner_join(z$diversity,subset(m,mask=="shared"&draw==1),by=c("year","frame","target"),suffix=c("_cluster","_fit"))
stopifnot(nrow(a)==324,all(a$pages_cluster+a$omitted==a$hits))
perf <- m |> group_by(year,frame,target,other,mask) |>
  summarise(pages=first(pages),hits=first(hits),prevalence=first(prevalence),test_books=first(test_books),
            both_books=first(both_books),min_ap=min(ap),max_ap=max(ap),min_roc=min(roc),max_roc=max(roc),
            across(c(ap,roc,book_auc,f1,loss),mean),.groups="drop")
sim <- s |> group_by(year,frame,target,other) |>
  summarise(lo=min(cosine),hi=max(cosine),across(c(js_bits,cosine,overlap50),mean),.groups="drop")
trans <- t |> group_by(year,frame,source,target,scope) |>
  summarise(pages=first(pages),hits=first(hits),prevalence=first(prevalence),
            across(c(ap,own_ap,roc,own_roc),mean),.groups="drop")
support <- r |> group_by(year,frame,target,other,mask,word) |>
  summarise(draws=n(),median_rank=median(rank),mass=sum(mass)/5,.groups="drop") |>
  arrange(year,frame,mask,target,other,desc(draws),median_rank,desc(mass),word)
stopifnot(nrow(perf)==162,nrow(sim)==54,nrow(trans)==216,all(support$draws<=5))
for(n in names(z))emit6(z[[n]],n)
emit6(pp,"patterns")
emit6(m,"scores")
emit6(perf,"performance")
emit6(r,"rankings")
emit6(support,"support")
emit6(s,"similarity_draws")
emit6(sim,"similarity")
emit6(t,"transfer_draws")
emit6(trans,"transfer")
print(z$stability)
print(perf |> filter(mask=="pair",target=="liberty") |> select(year,frame,roc,book_auc,both_books))
print(sim |> filter(frame=="union"))
cat("Verified all 810 fitted models, 1,080 transfer evaluations and 324 cluster distributions.\n")
