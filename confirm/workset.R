# A read-only EF2 export. A successful HTTP request alone is not sufficient.
# Validate every volume row and the terminal EOF, including for cached files.
read_rollup <- function(file, query) {
  docs <- jsonlite::fromJSON(file)[["result-set"]]$docs
  stopifnot(is.data.frame(docs), nrow(docs)>1L,
            all(c("EOF","volumeid_s","count(*)") %in% names(docs)),
            identical(which(docs$EOF %in% TRUE),nrow(docs)), !("EXCEPTION" %in% names(docs)))
  tab <- docs[-nrow(docs),,drop=FALSE]
  x <- data.frame(htid=tab$volumeid_s,n=tab[["count(*)"]])
  stopifnot(!anyNA(x), !anyDuplicated(x$htid),all(nzchar(x$htid)),all(x$n>0),all(x$n==floor(x$n)))
  attr(x,"query") <- query
  attr(x,"source") <- "HTRC EF2 SOLR stream"
  class(x) <- c("hathi_workset",class(x))
  x
}

get_rollup <- function(term,years=NULL,cache,raw_path=NULL,timeout=3600) {
  stopifnot(length(term)==1,grepl("^[a-z]+$",term),is.null(years) ||
              (is.numeric(years) && length(years)>0 && all(years %in% 1400:2100)))
  q <- paste0("(en_htrctokentext:",term,")")
  if (length(years)) {
    dates <- paste0("(volumepubDate_txt:",years,")",collapse=" OR ")
    q <- paste0("((",dates,") AND ",q,")")
  }
  url <- hathiTools:::build_solr_query(q=q,fq=NULL,volumes_only=TRUE)
  dest <- file.path(cache,paste0(term,"-",if(length(years)) paste(years,collapse="-") else "all",".rds"))
  if (file.exists(dest)) {
    x <- readRDS(dest)
    stopifnot(identical(attr(x,"query"),q))
    return(x)
  }
  if (is.null(raw_path)) {
    raw_path <- paste0(dest,".json.part")
    if (file.exists(raw_path)) stop("Validate or move the existing partial export first.")
    curl::curl_download(url,raw_path,handle=curl::new_handle(connecttimeout=15,timeout=timeout))
  }
  x <- read_rollup(raw_path,q)
  attr(x,"url") <- url
  saveRDS(x,paste0(dest,".tmp"))
  stopifnot(file.rename(paste0(dest,".tmp"),dest))
  x
}
