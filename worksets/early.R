# Collect one small decade outside the Slurm allocation. Stage only complete
# .json responses under seed/ ahead of the main collector's turn.
root <- commandArgs(TRUE)[1]
dir.create(file.path(root,"seed"),showWarnings=FALSE)
terms <- strsplit("democratic liberty freedom equality suffrage representation republic republican aristocracy monarchy dictatorship tyranny"," ")[[1]]
dates <- paste0("(volumepubDate_txt:",1700:1709,")",collapse=" OR ")
for (term in terms) {
  q <- paste0("((",dates,") AND (en_htrctokentext:",term,"))")
  url <- hathiTools:::build_solr_query(q=q,fq=NULL,volumes_only=TRUE)
  path <- file.path(root,"seed",paste0(term,"-1700s.json"))
  if (!file.exists(path)) {
    temp <- paste0(path,".part")
    curl::curl_download(url,temp,handle=curl::new_handle(connecttimeout=15,timeout=300))
    docs <- jsonlite::fromJSON(temp,simplifyVector=FALSE)[["result-set"]]$docs
    stopifnot(length(docs)>0L,isTRUE(docs[[length(docs)]]$EOF),
              !any(vapply(docs,function(x) !is.null(x$EXCEPTION),logical(1))))
    hit <- head(docs,-1L)
    ids <- vapply(hit,"[[",character(1),"volumeid_s")
    stopifnot(all(nzchar(ids)), !anyDuplicated(ids),all(vapply(hit,"[[",numeric(1),"count(*)")>0))
    stopifnot(file.rename(temp,path))
    message(term," ",length(ids))
  }
}
