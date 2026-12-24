# Private design and transfer checks. Emit only group counts.
# Called by report.R. Recheck the extension against the original frozen workset lists.
base6 <- "exports/shared20-20261222"
read6 <- function(file)read.delim(file.path(base6,file),colClasses="character",quote="",na.strings=NULL)
overlap <- read.delim(file.path(base6,"state/overlap.tsv"))
pools <- read.delim(file.path(base6,"state/pools.tsv"))
allbooks <- list()
design <- list()
for(y in extension){
  a <- read6(sprintf("design/%s/draw.tsv",y))
  m <- read6(sprintf("design/%s/members.tsv",y))
  check_book_roles(a)
  allbooks[[as.character(y)]] <- a
  lookup <- match(m$htid,a$htid)
  stopifnot(!anyDuplicated(m[c("frame","draw","bib")]),all(a$bib[lookup]==m$bib),all(a$role[lookup]==m$role),
            setequal(a$htid,m$htid),all(m$period==y),all(a$period==y))
  lists <- lapply(terms6,function(t){
    archive <- if(t == "democracy") "concept-worksets-20261220" else "v5-20261221"
    p <- gzfile(file.path("exports",archive,sprintf("lists/%s-%s.tsv.gz",t,y)),"rt")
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
reserved <- unique(unlist(lapply(pilot, function(y) {
  read.delim(sprintf("exports/v6-20261222/design/%s/draw.tsv", y), quote="", colClasses="character",na.strings=NULL)$bib
})))
stopifnot(length(reserved)==79429, !any(books$bib %in% reserved), nrow(books)==185427)
waves <- rbind(read6("verified/fit.tsv"),read6("verified/recovered-fit.tsv"))
stopifnot(nrow(waves)==210, identical(sort(as.integer(waves$id)),0:209),
          all(extension[as.integer(waves$id)%/%15+1]==waves$year),
          all(frames[as.integer(waves$id)%/%5%%3+1]==waves$frame),
          all(as.integer(waves$id)%%5+1==waves$draw))
missing <- read6("state/missing.tsv")
added <- read.delim(file.path(base6,"verified/added.tsv"),header=FALSE,quote="",colClasses="character")
stopifnot(ncol(added)==3,all(grepl("^[0-9a-f]{64}$",added[[3]])),all(as.numeric(added[[2]])>0),
          !anyDuplicated(added[[1]]),setequal(added[[1]],missing$htid),all(added[[1]]%in%books$htid))
cat(nrow(books),"selected volumes,",nrow(added),"additions,",sum(as.numeric(added[[2]])),"bytes\n")
emit(overlap,"new_overlap")
design <- merge(do.call(rbind,design),pools,by=c('year','frame'),suffixes=c('','_pool'))
stopifnot(nrow(design)==42,all(design$train>=1500),all(design$test_pool>=200),all(design$calibrate_pool>=120))
cat(length(unique(books$bib)), "catalogue records. No overlap with the", length(reserved),"pilot records.\n")
usage <- read.csv(file.path(base6,"accounting.csv"))
complete <- subset(usage,state=="COMPLETED")
expected <- c("s20-extract"=364,"s20-pack"=12,"s20-pilot"=45,"s20-fit"=105,"s20-sync"=1)
stopifnot(all(complete$jobs[match(names(expected),complete$stage)]==expected),
          all(usage$used_hours>0),all(usage$allocated_hours>0))
emit(usage,"accounting")
cat("Total CPU efficiency including failed transfer attempt:",
    sum(usage$used_hours)/sum(usage$allocated_hours),"\n")
