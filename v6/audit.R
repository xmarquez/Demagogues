# Private design and transfer checks. Emit only group counts.
base6 <- "exports/v6-20261222"
out6 <- "data/v6_20261222"
dir.create(out6,recursive=TRUE,showWarnings=FALSE)
emit6 <- function(x,name)write.csv(x,file.path(out6,paste0(name,".csv")),row.names=FALSE,na="",fileEncoding="UTF-8")
read6 <- function(file)read.delim(file.path(base6,file),colClasses="character",quote="",na.strings=NULL)
overlap <- read.delim(file.path(base6,"state/overlap.tsv"))
pools <- read.delim(file.path(base6,"state/pools.tsv"))
allbooks <- list()
design <- list()
for(y in years){
  a <- read6(sprintf("design/%s/draw.tsv",y))
  m <- read6(sprintf("design/%s/members.tsv",y))
  check_book_roles(a)
  allbooks[[as.character(y)]] <- a
  lookup <- match(m$htid,a$htid)
  stopifnot(!anyDuplicated(m[c("frame","draw","bib")]),all(a$bib[lookup]==m$bib),all(a$role[lookup]==m$role),
            setequal(a$htid,m$htid),all(m$period==y),all(a$period==y))
  lists <- lapply(terms6,function(t){
    p <- gzfile(file.path(base6,sprintf("lists/%s-%s.tsv.gz",t,y)),"rt")
    on.exit(close(p))
    lines <- readLines(p)
    ids <- sub("\\t.*","",lines)
    stopifnot(!anyDuplicated(ids),all(as.integer(sub("^.*\\t","",lines))>0))
    ids
  })
  ids <- unique(unlist(lists))
  bits <- as.vector(sapply(lists,function(v)as.integer(ids%in%v))%*%c(1,2,4))
  o <- overlap[overlap$year==y,]
  stopifnot(all(bits[match(a$htid,ids)]==as.integer(a$mask)),all(tabulate(bits,7)==o$volumes),all(o$mask==1:7))
  for(f in frames){
    b <- m[m$frame==f,]
    stopifnot(nrow(b)==7820,all(table(b$draw)==c(320,rep(1500,5))),
              all((b$role=="train")== (b$draw!="0")),sum(b$role=="test")==200,sum(b$role=="calibrate")==120)
    mask <- as.integer(a$mask[match(b$htid,a$htid)])
    allowed <- switch(f,union=1:7,democracy=c(1,3,5,7),intersection=7)
    stopifnot(all(mask%in%allowed))
    design[[paste(y,f)]] <- data.frame(year=y,frame=f,eligible=sum(bits%in%allowed),
      train_union=length(unique(b$htid[b$role=="train"])),test=200,calibrate=120,
      test_also_union=sum(b$htid[b$role=="test"]%in%m$htid[m$frame=="union"&m$role=="test"]),
      test_also_intersection=sum(b$htid[b$role=="test"]%in%m$htid[m$frame=="intersection"&m$role=="test"]),
      test_also_democracy=sum(b$htid[b$role=="test"]%in%m$htid[m$frame=="democracy"&m$role=="test"]))
  }
}
books <- do.call(rbind,allbooks)
check_book_roles(books)
stopifnot(!anyDuplicated(unique(books[c("bib","period")])$bib))
missing <- read6("state/missing.tsv")
added <- read.delim(file.path(base6,"state/added.tsv"),header=FALSE,quote="",colClasses="character")
stopifnot(ncol(added)==3,all(grepl("^[0-9a-f]{64}$",added[[3]])),all(as.numeric(added[[2]])>0),
          !anyDuplicated(added[[1]]),setequal(added[[1]],missing$htid),all(added[[1]]%in%books$htid))
cat(nrow(books),"selected volumes,",nrow(added),"additions,",sum(as.numeric(added[[2]])),"bytes\n")
emit6(overlap,"overlap")
emit6(merge(do.call(rbind,design),pools,by=c("year","frame"),suffixes=c("","_pool")),"design")
