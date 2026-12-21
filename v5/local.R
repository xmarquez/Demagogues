# Serial fallback for slow exports, to avoid reserving compute cores for a remote HTTP request.
# Run from the root with the outstanding term-decade names as arguments.
root <- "exports/v5-20261221"
core <- "solr345678-faceted-htrc-full-ef2-shards24x2"
endpoint <- function(term,year,width=10L){
  years <- paste0("(volumepubDate_txt:",year+seq_len(width)-1L,")",collapse=" OR ")
  q <- paste0("((",years,") AND (en_htrctokentext:",term,"))")
  expr <- sprintf('rollup(search(%s,qt="/export",q="%s",sort="volumeid_s asc",fl="volumeid_s,id",indent="off",wt="json"),over="volumeid_s",count(*))',core,q)
  paste0("https://solr2.htrc.illinois.edu/robust-solr8/",core,"/stream?expr=",utils::URLencode(expr,reserved=TRUE))
}
request <- function(term,year,width,part){
  if(Sys.getenv("VALIDATE_ONLY")!="1"){
    curl::curl_download(endpoint(term,year,width),part,quiet=TRUE,
      handle=curl::new_handle(connecttimeout=20,timeout=3600,accept_encoding="gzip",
                              low_speed_limit=100,low_speed_time=240,maxfilesize=268435456))
  }
  x <- jsonlite::fromJSON(part)[["result-set"]]$docs
  stopifnot(is.data.frame(x),nrow(x)>1,!"EXCEPTION" %in% names(x),
            isTRUE(tail(x$EOF,1)),!any(head(x$EOF,-1),na.rm=TRUE),is.na(tail(x$volumeid_s,1)))
  h <- head(x$volumeid_s,-1)
  n <- head(x[["count(*)"]],-1)
  stopifnot(length(n)==length(h),all(grepl("^[A-Za-z0-9_-]+[.][^[:space:]]+$",h)),
            !anyNA(h),!anyDuplicated(h),all(n>0),all(as.integer(n)==n))
  data.frame(h=h,n=n)
}
process <- function(id){
  stopifnot(grepl("^(liberty|freedom)-(1[789][0-9]0|20[01]0)$",id))
  bits <- strsplit(id,"-",fixed=TRUE)[[1]]
  term <- bits[1]
  year <- as.integer(bits[2])
  path <- file.path(root,paste0(id,".tsv.gz"))
  if(file.exists(path))return(invisible(TRUE))
  width <- as.integer(Sys.getenv("SOLR_YEARS","10"))
  stopifnot(width%in%c(1L,2L,5L,10L))
  pieces <- lapply(seq(year,year+9,by=width),function(y){
    stem <- if(width==10L)id else paste(term,y,y+width-1L,sep="-")
    part <- file.path(root,paste0(stem,".json.part"))
    verified <- file.path(root,paste0(stem,".rds"))
    if(width!=10L && file.exists(verified))return(readRDS(verified))
    x <- request(term,y,width,part)
    if(width!=10L) {
      saveRDS(x,paste0(verified,".part"))
      stopifnot(file.rename(paste0(verified,".part"),verified))
      message(Sys.time()," ",stem," verified")
    }
    x
  })
  z <- do.call(rbind,pieces)
  stopifnot(!anyDuplicated(z$h))
  i <- order(z$h,method="radix")
  h <- z$h[i]
  n <- z$n[i]
  con <- gzfile(paste0(path,".part"),"wt",compression=3)
  tryCatch(writeLines(paste(h,n,sep="\t"),con),finally=close(con))
  stopifnot(file.rename(paste0(path,".part"),path))
  message(Sys.time()," ",id," complete ",length(n))
}
fail <- 0
errors <- character()
for(id in commandArgs(TRUE)){
  message(Sys.time()," ",id)
  ok <- tryCatch({process(id); TRUE},error=function(e){message(conditionMessage(e)); FALSE})
  if(!ok){
    errors <- c(errors,id)
    fail <- fail+1
    if(fail>=3)stop("Repeated incomplete or failed exports")
    Sys.sleep(20)
  } else fail <- 0
}
if(length(errors))stop("Incomplete slices: ",paste(errors,collapse=", "))
