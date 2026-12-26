# Rscript --vanilla shared_turns/words.R
source("shared_turns/common.R")
ref <- subset(read.csv(file.path(prior,"similarity_draws.csv")),
              comparison=="matched" & target=="democracy")
terms <- read.delim("shared_turns/terms.tsv")
changes <- list()
for(f in frames) for(mask0 in c("shared","strict")) for(y in focal) {
  message(f," ",mask0," ",y)
  yrs <- y+c(-10,0,10)
  by_draw <- lapply(rep(yrs,each=5)+1:5,function(key){
    yr <- key%/%10*10
    i <- key%%10
    z <- overlap(get_models(yr,f,i,mask0))
    v <- subset(ref,year==yr & frame==f & mask==mask0 & draw==i)
    stopifnot(nrow(v)==2,abs(1-sum(z$df)-v$js_bits[v$other=="freedom"])<1e-9,
              abs(1-sum(z$dl)-v$js_bits[v$other=="liberty"])<1e-9)
    z[z$df>0 | z$dl>0,]
  })
  words <- unique(unlist(lapply(by_draw, function(z)z$word)))
  aligned <- function(k) vapply(by_draw,function(z){
    b <- numeric(length(words))
    b[match(z$word,words)] <- z[[k]]
    b
  },numeric(length(words)))
  df <- aligned("df")
  dl <- aligned("dl")
  diff <- df-dl
  before <- function(a) rowMeans(a[,1:5])
  now <- function(a) rowMeans(a[,6:10])
  after <- function(a) rowMeans(a[,11:15])
  # All 25 comparisons, since a draw number has no special meaning across decades.
  wins <- losses <- numeric(length(words))
  for(i in 1:5)for(j in 6:10) {
    delta <- diff[,j]-diff[,i]
    wins <- wins+(delta>0)
    losses <- losses+(delta<0)
  }
  out <- data.frame(frame=f,mask=mask0,year=y,word=words,group=terms$group[match(words,terms$word)],
    previous=before(diff),current=now(diff),following=after(diff),change=now(diff)-before(diff),
    df_change=now(df)-before(df),dl_change=now(dl)-before(dl),
    wins=wins,losses=losses)
  out$group[is.na(out$group)] <- "other"
  stopifnot(max(abs(out$change-out$df_change+out$dl_change))<1e-10)
  changes[[length(changes)+1]] <- out
}
all <- do.call(rbind,changes)
groups <- aggregate(cbind(previous,current,following,change,df_change,dl_change) ~ frame+mask+year+group,all,sum)
save_table(groups,"groups")
# Keep the strongest shifts and all listed words with nonzero shared mass in the six decades.
keep <- unlist(lapply(changes,function(a) a$word[head(order(-abs(a$change),a$word),50)]))
leaders <- subset(all,word %in% c(keep,terms$word))
save_table(leaders[order(leaders$year,leaders$frame,leaders$mask,-abs(leaders$change)),],"words")
for(y in focal) {
  a <- subset(all,year==y & frame=="intersection" & mask=="shared")
  print(head(a[order(-abs(a$change)),c("year","word","change","df_change","dl_change","wins","losses")],14),digits=4)
}
