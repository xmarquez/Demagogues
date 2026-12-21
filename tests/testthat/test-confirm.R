source(here::here("confirm","groups.R"))
source(here::here("confirm","workset.R"))
test_that("bootstrap AP preserves ties and resamples whole records", {
  suppressPackageStartupMessages(library(Matrix))
  withr::local_dir(here::here())
  source("confirm/common.R",local=TRUE)
  y <- rep(c(TRUE,FALSE,FALSE),5)
  s <- c(3,1,4,1,5,9,2,6,5,3,5,8,9,7,9)/10
  b <- rep(1:5,each=3)
  weights <- cbind(rep(1,5),c(2,0,2,1,0))
  expected <- apply(weights,2,function(w) {
    i <- rep(seq_along(b),w[b])
    yardstick::average_precision_vec(factor(y[i]),s[i],event_level="second")
  })
  expect_equal(book_ap(y,s,b,weights),expected)
  expect_equal(book_ap(y,rep(.5,length(s)),b,weights),rep(1/3,2))
})

test_that("cluster agreement ignores label ordering", {
  x <- rep(1:4,each=5)
  expect_equal(ari(x,5-x),1)
  expect_lt(ari(x,rep(1:4,5)),.1)
})

test_that("an incomplete or duplicate SOLR response cannot become a workset", {
  f <- tempfile()
  row <- '{"volumeid_s":"example.123","count(*)":4}'
  eof <- '{"EOF":true}'
  write_docs <- function(...) {
    writeLines(paste0('{"result-set":{"docs":[',paste(c(...),collapse=","),']}}'),f)
  }
  write_docs(row,eof)
  expect_equal(read_rollup(f,"example")$htid,"example.123")
  write_docs(row,row,eof)
  expect_error(read_rollup(f,"example"))
  write_docs(row,row)
  expect_error(read_rollup(f,"example"))
})
