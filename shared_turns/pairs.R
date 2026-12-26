# AUC counts positive/negative page pairs, with a half point for a tie.
# For each book find the wins involving one or both of its pages. The same-book
# wins enter twice, so add those back once when removing the book.
pair_counts <- function(y,s,book) {
  groups <- split(seq_along(book),book)
  p <- sum(y)
  n <- sum(!y)
  a <- rank(s)
  # A positive earns the number of negatives below it plus half of ties.
  # A negative contributes the number of positives above it plus half of ties.
  v <- numeric(length(y))
  v[y] <- a[y]-rank(s[y])
  v[!y] <- p-(a[!y]-rank(s[!y]))
  total <- sum(v[y])
  stopifnot(total==sum(v[!y]))
  bybook <- vapply(groups,function(i) {
    z <- y[i]
    h <- sum(z)
    k <- sum(!z)
    inside <- if(h*k==0) 0 else sum(rank(s[i])[z])-h*(h+1)/2
    c(h=h,k=k,inside=inside,without=total-sum(v[i])+inside)
  },numeric(4))
  h <- bybook["h",]
  k <- bybook["k",]
  w <- h*k
  inside <- sum(bybook["inside",])
  stopifnot(sum(w)>0,all(p>h),all(n>k))
  leave <- bybook["without",]/((p-h)*(n-k))
  same <- inside/sum(w)
  cross <- (total-inside)/(p*n-sum(w))
  frac <- sum(w)/(p*n)
  stopifnot(abs(same*frac+cross*(1-frac)-total/(p*n))<1e-10)
  list(pool=total/(p*n),same=same,cross=cross,same_fraction=frac,
       equal=mean((bybook["inside",]/w)[w>0]),leave=leave)
}

pair_gap <- function(p,l,f) {
  y <- bitwAnd(p$mask,1L)>0L
  one <- function(scores) {
    a <- pair_counts(y,scores,p$htid)
    c(pool=a$pool,same=a$same,cross=a$cross,equal=a$equal,a$leave)
  }
  a <- apply(f,2,one)-apply(l,2,one)
  b <- rowMeans(a)
  frac <- pair_counts(y,l[,1],p$htid)$same_fraction
  leave <- b[-(1:4)]
  data.frame(pool=unname(b[1]),same=unname(b[2]),cross=unname(b[3]),equal=unname(b[4]),
             same_fraction=frac,min_leave=min(leave),max_leave=max(leave),
             max_abs_change=max(abs(leave-b[1])),positive_leave=sum(leave>0),books=length(leave))
}
