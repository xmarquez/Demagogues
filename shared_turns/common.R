# Source from the project root. Uses the original tag pooling and AUC helpers.
if (.Platform$OS.type=="windows") invisible(Sys.setlocale("LC_CTYPE",".UTF-8"))
source("v6/refit.R")
turn_years <- seq(1900,1950,10)
focal <- c(1910,1940)
private <- "exports/shared-turns"
output <- "data/shared_turns_20261222"
prior <- "data/shared20_20261222"
save_table <- function(x,name) {
  stopifnot(nrow(x)>0,!any(names(x) %in% c("htid","bib","seq","score","title","author")))
  dir.create(output,recursive=TRUE,showWarnings=FALSE)
  write.csv(x,file.path(output,paste0(name,".csv")),row.names=FALSE,na="",fileEncoding="UTF-8")
}
original <- function(y,frame,draw=NULL) {
  base <- if(y %in% years) "v6-refit-20261222" else "shared20-20261222"
  file <- if(is.null(draw)) sprintf("pages-%s-%s.rds",y,frame) else sprintf("refit-%s-%s-%s.rds",y,frame,draw)
  readRDS(file.path("exports",base,"results",file))
}
get_models <- function(y,f,i,mask) {
  if(mask=="strict"){
    a <- readRDS(sprintf("exports/shared20-20261222/results/strict-%s-%s-%s.rds",y,f,i))
    z <- a$models
  } else {
    a <- original(y,f,i)
    z <- setNames(a$models[paste("shared",terms6)],terms6)
  }
  stopifnot(a$year==y,a$frame==f,a$draw==i,identical(names(z),terms6))
  z
}

# Per-word contribution to 1 - JS(p,q) in bits. Zero for disjoint support.
shared_mass <- function(p,q) {
  stopifnot(length(p)==length(q),all(p>=0),all(q>=0))
  z <- numeric(length(p))
  i <- p>0 & q>0
  x <- p[i]
  y <- q[i]
  z[i] <- (x*log2(1+y/x)+y*log2(1+x/y))/2
  z
}
overlap <- function(z) {
  p <- lapply(z,function(v)profile6(v$beta))
  words <- unique(unlist(lapply(p,names),use.names=FALSE))
  w <- vapply(p,function(x){a <- x[match(words,names(x))];a[is.na(a)] <- 0; unname(a)},numeric(length(words)))
  stopifnot(all(abs(colSums(w)-1)<1e-9))
  df <- shared_mass(w[,"democracy"],w[,"freedom"])
  dl <- shared_mass(w[,"democracy"],w[,"liberty"])
  data.frame(word=words,df=df,dl=dl,gap=df-dl)
}
