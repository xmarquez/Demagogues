# Synthetic checks for alignment, signs, denominators and the decade comparison.
# Does not use private data. Run from the repository root.
if (.Platform$OS.type=="windows") invisible(Sys.setlocale("LC_CTYPE",".UTF-8"))
suppressPackageStartupMessages(library(dplyr))
source("v6/refit.R")
source("shared20/compare.R")
z <- lapply(1:5, function(i) {
  # Democracy and freedom match exactly in a draw. Liberty has disjoint support.
  b <- setNames(c(.75,.25), c("voting",paste0("other",i)))
  list(year=1950,frame="intersection",draw=i,shared=list(democracy=b,liberty=c(statue=1),freedom=rev(b)))
})
s <- compare20(z,"shared")
stopifnot(nrow(s)==105, sum(s$comparison=="within")==30,sum(s$comparison=="different")==60,
          sum(s$comparison=="matched")==15)
check <- s |> filter(comparison=="matched",target=="democracy")
stopifnot(all(check$js_bits[check$other=="freedom"]==0),all(check$js_bits[check$other=="liberty"]==1))
summ <- s |> group_by(year,frame,target,other,mask,comparison) |>
  summarise(across(c(js_bits,cosine,overlap50),mean),.groups="drop")
g <- gaps20(summ)
matched <- filter(g,comparison=="matched")
different <- filter(g,comparison=="different")
stopifnot(matched$js_gap==1,matched$cosine_gap==1,matched$overlap_gap==2,
          abs(different$js_gap-.75)<1e-10,different$overlap_gap==1)
g <- bind_rows(matched,matched,different,different)
g$year <- c(1910,1920,1950,1960)
c1 <- contrast20(g)
stopifnot(all(c1$n_early==2),all(c1$n_late==2),
          max(abs(c(c1$change[1],c1$min_leave_one_out[1],c1$max_leave_one_out[1])+.25))<1e-10)
cat("Shared-books comparison checks passed.\n")
