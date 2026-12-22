# Positive coefficients from the sparse refits. A missing spelling has zero weight.
profiles20 <- function(fits) {
  lapply(fits, function(f) {
    p <- profile6(f$beta)
    stopifnot(sum(p) > 0)
    p[p > 0]
  })
}

# All 15 profiles in one sample and decade are aligned before measuring distances.
# Index by target, then draw. Use the same tie rule as v6 for the leading words.
compare20 <- function(z, mask) {
  stopifnot(length(z)==5L, identical(as.integer(sapply(z, function(v) v$draw)), 1:5))
  profiles <- unlist(lapply(terms6, function(t) lapply(z, function(v) v[[mask]][[t]])), recursive=FALSE)
  vocabulary <- unique(unlist(lapply(profiles, names),use.names=FALSE))
  coeff <- matrix(0, nrow=length(vocabulary), ncol=15)
  for(i in 1:15) coeff[match(names(profiles[[i]]), vocabulary),i] <- profiles[[i]]
  stopifnot(max(abs(colSums(coeff)-1)) < 1e-9)
  tops <- lapply(profiles,function(p) leading(p)$word)
  dots <- crossprod(coeff)
  cosines <- dots / sqrt(outer(diag(dots),diag(dots)))
  entropy <- function(p) { nz <- p[p>0]; -sum(nz*log2(nz)) }
  ent <- vapply(profiles,entropy,numeric(1))
  ij <- combn(15,2)
  first <- ij[1,]
  second <- ij[2,]
  noun <- rep(terms6,each=5)
  draw <- rep(1:5,3)
  js <- vapply(1:ncol(ij),function(k) {
    i <- first[k]
    j <- second[k]
    entropy((coeff[,i]+coeff[,j])/2) - (ent[i]+ent[j])/2
  },numeric(1))
  overlap <- vapply(1:ncol(ij),function(k) length(intersect(tops[[first[k]]],tops[[second[k]]])),integer(1))
  data.frame(year=z[[1]]$year,frame=z[[1]]$frame,mask=mask,
             target=noun[first],other=noun[second],draw=draw[first],draw2=draw[second],
             comparison=ifelse(noun[first]==noun[second],"within",ifelse(draw[first]==draw[second],"matched","different")),
             js_bits=js,cosine=cosines[t(ij)],overlap50=overlap)
}

# Signed proximity and the level of divergence between liberty and freedom.
gaps20 <- function(s) {
  a <- s |> filter(comparison!="within") |>
    mutate(pair=case_when(target=="liberty" ~ "lf",other=="freedom" ~ "df",TRUE ~ "dl")) |>
    select(year,frame,mask,comparison,pair,js_bits,cosine,overlap50)
  k <- c("year","frame","mask","comparison")
  b <- reshape(as.data.frame(a),idvar=k,timevar="pair",direction="wide")
  b |> transmute(year,frame,mask,comparison,js_gap=js_bits.dl-js_bits.df,cosine_gap=cosine.df-cosine.dl,
                 overlap_gap=overlap50.df-overlap50.dl,lf_js=js_bits.lf,lf_closest=js_bits.lf<pmin(js_bits.df,js_bits.dl))
}

# New decades only, equally weighted, in the order of the frozen protocol.
contrast20 <- function(g) {
  g <- g[order(g$year),]
  early <- g$year <= 1930
  late <- g$year >= 1950
  stopifnot(all(early|late))
  do.call(rbind,lapply(c("js_gap","cosine_gap","overlap_gap","lf_js"), function(var) {
    x <- g[[var]]
    delta <- function(keep) mean(x[late & keep]) - mean(x[early & keep])
    omit <- vapply(g$year, function(y) delta(g$year!=y),numeric(1))
    data.frame(metric=var,n_early=sum(early),n_late=sum(late),
               early=mean(x[early]),late=mean(x[late]),change=delta(TRUE),
               early_positive=mean(x[early]>0),late_positive=mean(x[late]>0),
               min_leave_one_out=min(omit),max_leave_one_out=max(omit))
  }))
}
