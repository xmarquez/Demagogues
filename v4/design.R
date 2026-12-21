# Use the first feasibility split meeting the planned minimum counts for
# every supported term. Keep the exact same split across all ten terms.
terms <- c("marx","aristotle","tocqueville","liberty","freedom","equality","class","socialism","education","church")
years <- c(1860,1900,1920,1940,1970,1990)
out <- "exports/v4-20261221"
whichterm <- match(terms,read.csv("v3/terms.csv")$term)
one <- function(y){
  files <- sprintf("exports/v3-20261220/checks/%d-%02d.tsv",y,0:23)
  x <- do.call(rbind,lapply(files,read.delim,header=FALSE,colClasses=c(rep("character",3),rep("integer",62))))
  x <- x[x[[3]]=="train",]
  pos <- as.matrix(x[35+whichterm])
  neg <- as.matrix(x[5+whichterm])
  a <- rowsum(cbind(pos,neg,x[[5]]-pos,x[[4]]-neg),x[[2]])
  n <- nrow(a)
  set.seed(437L+y)
  group <- rep(1:3,c(n-2*floor(n/5),rep(floor(n/5),2)))
  for(i in 1:100) {
    split <- sample(group)
    ok <- rowsum(a,split)>=c(100,20,20) & rowsum((a>0)*1L,split)>=c(50,10,10)
    pass <- rowSums(matrix(colSums(ok)==3,nrow=length(terms)))==4
    if(all(pass | (y==1860 & terms=="marx"))) break
  }
  stopifnot(all(pass==(y!=1860 | terms!="marx")))
  role <- split[match(x[[2]],rownames(a))]
  stopifnot(!anyNA(role),!anyDuplicated(x[[1]]))
  tab <- data.frame(year=y,htid=x[[1]],bib=x[[2]],role=role,shard=(seq_len(nrow(x))-1)%%32)
  info <- do.call(rbind,lapply(1:3,function(r) {
    k <- role==r
    data.frame(year=y,term=terms,role=r,split=i,A=colSums(pos[k,]),B=colSums(neg[k,]),
               C=sum(x[[5]][k])-colSums(pos[k,]),D=sum(x[[4]][k])-colSums(neg[k,]),
               A_records=colSums(rowsum(pos[k,],x[[2]][k])>0),supported=pass)
  }))
  print(c(y,i,n))
  list(tab=tab,info=info)
}
z <- lapply(years,one)
write.table(do.call(rbind,lapply(z,"[[","tab")),file.path(out,"context.tsv"),sep="\t",quote=FALSE,row.names=FALSE)
write.csv(do.call(rbind,lapply(z,"[[","info")),"data/v4_20261221/design.csv",row.names=FALSE)
