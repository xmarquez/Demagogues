# A sensitivity analysis using only volumes already extracted for the five draws.
set.seed(20261223)
root <- "exports/stability-20261220"
x <- read.delim(file.path(root,"draw.tsv"),colClasses="character")
tab <- do.call(rbind,lapply(c(1860,1940,1990),function(y){
  z <- subset(x,period==y & role=="train",select=c(period,htid,bib))
  do.call(rbind,lapply(1:5,function(j) {
    s <- z[sample.int(nrow(z)),]
    s <- s[!duplicated(s$bib),]
    s <- s[sample.int(nrow(s),6000),]
    data.frame(s,rep=rep(2*j-c(1,0),each=3000),position=1:3000)
  }))
}))
stopifnot(nrow(tab)==90000,!anyDuplicated(data.frame(tab[c("period","bib")],pair=ceiling(tab$rep/2))))
write.table(tab,file.path(root,"disjoint.tsv"),row.names=FALSE,quote=FALSE,sep="\t")
