# Small examples including tied page scores, a volume with one label and disjoint word support.
source("shared_turns/common.R")
source("shared_turns/pairs.R")
a <- c(.2,.5,.3,0)
b <- c(.1,0,.6,.3)
names(a) <- names(b) <- letters[1:4]
stopifnot(max(abs(shared_mass(a,a)-a))<1e-12,
          all(shared_mass(c(0,1),c(1,0))==0),
          abs(1-sum(shared_mass(a,b))-compare6(a,b)$js_bits)<1e-12)
y <- c(TRUE,FALSE,FALSE,TRUE,FALSE,TRUE,FALSE,FALSE,TRUE)
book <- rep(letters[1:4],c(3,2,3,1))
s <- c(1,1,1,2,3,3,1,1,2)
manual <- function(y,s) mean(outer(s[y],s[!y],">")+.5*outer(s[y],s[!y],"=="))
for(scores in list(s,-s,rep(1,length(y)))) {
  a <- pair_counts(y,scores,book)
  eq <- outer(book[y],book[!y],"==")
  wins <- outer(scores[y],scores[!y],">")+.5*outer(scores[y],scores[!y],"==")
  stopifnot(a$pool==mean(wins),a$same==mean(wins[eq]),a$cross==mean(wins[!eq]),
            a$same_fraction==mean(eq))
  for(k in unique(book))stopifnot(a$leave[k]==manual(y[book!=k],scores[book!=k]))
}
message("Passed overlap, ties, single-label books and every leave-one-book-out check.")
