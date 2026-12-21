# Read each census shard once. Use the original 3,000-book draws, the
# pool of v2 training volumes and the two independent v2 assessment splits.
terms <- read.csv("v3/terms.csv",stringsAsFactors=FALSE)
years <- c(1860,1900,1920,1940,1970,1990)
out <- "data/v3_20261220"
coverage <- read.csv("data/v2_20261220/coverage.csv")
stopifnot(nrow(terms)==30,!anyDuplicated(terms$term))
# Hypothetical 60/20/20 splits of the training pool only. All volumes for
# a record stay together. The same assignment applies to all 30 terms.
resplit <- function(cells,vols,y) {
  use <- vols[[3]]=="train"
  books <- vols[[2]][use]
  counts <- do.call(cbind,lapply(cells,function(x) rowsum(x[use,,drop=FALSE],books)))
  n <- nrow(counts)
  set.seed(437L+y)
  groups <- rep(1:3,c(n-2*floor(n/5),rep(floor(n/5),2)))
  ok <- replicate(100,{
    split <- sample(groups)
    pages <- rowsum(counts,split)
    keys <- rowsum((counts>0L)*1L,split)
    valid <- pages>=c(100,20,20) & keys>=c(50,10,10)
    rowSums(matrix(colSums(valid)==3,nrow=nrow(terms)))==4
  })
  data.frame(year=y,term=terms$term,splits_passed=rowSums(ok))
}
census_year <- function(y){
  files <- sprintf("exports/v3-20261220/checks/%d-%02d.tsv",y,0:23)
  vols <- do.call(rbind,lapply(files,read.delim,header=FALSE,colClasses=c(rep("character",3),rep("integer",62))))
  design <- function(x) read.delim(sprintf("exports/v2-20261220/design/%s-%d.tsv",x,y),colClasses="character")
  a <- design("draw")
  m <- design("members")
  id <- match(vols[[1]],a$htid)
  control <- subset(coverage,year==y)
  stopifnot(!anyNA(id),!anyDuplicated(id),length(id)==nrow(a),
            identical(vols[[2]],a$bib[id]),identical(vols[[3]],a$role[id]),
            sum(vols[[4]]+vols[[5]])==control$eligible,sum(vols[[5]])==control$positive)
  b <- as.matrix(vols[6:35])
  a1 <- as.matrix(vols[36:65])
  cells <- list(A=a1,B=b,C=vols[[5]]-a1,D=vols[[4]]-b)
  stopifnot(all(vapply(cells,min,0)>=0))
  tabulate_set <- function(idx,split){
    v <- vols[idx,]
    z <- lapply(cells,function(x)x[idx,,drop=FALSE])
    r <- data.frame(year=y,split=split,terms,volumes=nrow(v),records=length(unique(v[[2]])),
                    pages=sum(v[[4]]+v[[5]]),positive=sum(v[[5]]))
    for(k in names(z)){
      counts <- rowsum(z[[k]],v[[2]],reorder=FALSE)
      r[[paste0(k,"_pages")]] <- colSums(counts)
      r[[paste0(k,"_volumes")]] <- colSums(z[[k]]>0)
      r[[paste0(k,"_records")]] <- colSums(counts>0)
      if(k=="A"){
        r$largest_A_share <- apply(counts,2,max)/colSums(counts)
        r$effective_A_records <- colSums(counts)^2/colSums(counts^2)
      }
    }
    r$within_volume_AB <- colSums(z$A>0 & z$B>0)
    r$within_volume_AC <- colSums(z$A>0 & z$C>0)
    stopifnot(all(r$A_pages+r$C_pages==r$positive),
              all(r$B_pages+r$D_pages==r$pages-r$positive))
    r
  }
  table <- do.call(rbind,c(list(tabulate_set(rep(TRUE,nrow(vols)),"all")),
    lapply(c("train","calibrate","test"),function(g)tabulate_set(vols[[3]]==g,g)),
    lapply(1:5,function(j)tabulate_set(vols[[1]] %in% m$htid[m$rep==j],paste0("draw",j)))))
  list(cells=table,splits=resplit(cells,vols,y))
}
tables <- lapply(years,census_year)
d <- do.call(rbind,lapply(tables,"[[","cells"))
splits <- do.call(rbind,lapply(tables,"[[","splits"))
stopifnot(nrow(d)==1620,all(d$records[startsWith(d$split,"draw")]==3000))
write.csv(d,file.path(out,"cells.csv"),row.names=FALSE,na="")
# Planning heuristics only, set before inspecting counts. No significance test.
adequate <- function(x,n,r) with(x,A_pages>=n & A_records>=r & B_pages>=n & B_records>=r &
                                C_pages>=n & C_records>=r & D_pages>=n & D_records>=r)
pool <- subset(d,split=="train")
test <- subset(d,split=="test")
cal <- subset(d,split=="calibrate")
draw <- lapply(1:5,function(i) subset(d,split==paste0("draw",i)))
stopifnot(all(vapply(c(list(test,cal),draw),function(x) all(x$year==pool$year & x$term==pool$term),logical(1))))
r <- pool[c("year","family","term","A_pages","A_records","B_pages","B_records","within_volume_AB",
            "largest_A_share","effective_A_records")]
r$draws_ok <- Reduce("+",lapply(draw,adequate,n=100,r=50))
r$train_ok <- adequate(pool,100,50)
r$cal_A <- cal$A_pages
r$test_A <- test$A_pages
r$test_A_records <- test$A_records
r$cal_ok <- adequate(cal,20,10)
r$test_ok <- adequate(test,20,10)
stopifnot(identical(splits$term,r$term),all(splits$year==r$year))
r$splits_passed <- splits$splits_passed
r$stage <- ifelse(!r$train_ok,"sparse",ifelse(!r$cal_ok|!r$test_ok,"expand",
                                        ifelse(r$draws_ok==5,"repeat","pool")))
write.csv(r,file.path(out,"feasibility.csv"),row.names=FALSE,na="")
print(table(r$term,r$stage))
print(subset(r,term=="marx"),row.names=FALSE)
print(colSums(subset(d,split=="all" & term=="marx")[c("volumes","records","pages","positive")]))
