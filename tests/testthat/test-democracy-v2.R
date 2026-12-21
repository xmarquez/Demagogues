source(here::here("v2", "model.R"))
source(here::here("v2", "design.R"))
source(here::here("v2", "fit.R"))
source(here::here("v2", "analysis.R"))
source(here::here("R", "pilot_validation.R"))
source(here::here("R", "coefficient_stability.R"))

test_that("Laplace-smoothed multinomial predictions preserve column identities", {
  x <- Matrix::Matrix(matrix(c(4, 0, 0, 2), 2, dimnames = list(NULL, c("a_nn", "b_nn"))), sparse = TRUE)
  b <- v2_multinomial(x, c(TRUE, FALSE), x, x)
  expect_equal(unname(b$beta), log(c((5/6)/(1/4), (1/6)/(3/4))))
  expect_equal(b$cal, b$test)
  expect_gt(b$test[1], b$test[2])
  expect_error(v2_multinomial(x, c(TRUE, FALSE), x[, 2:1], x))
  expect_error(v2_multinomial(x, c(TRUE, TRUE), x, x))
})

test_that("one protocol covers both masks and matched adjacent caps", {
  cfg <- yaml::read_yaml(here::here("config","runs","democracy_v2.yml"))$v2
  p <- data.frame(cap=3000, previous=1500, following=3000, anchor=FALSE)
  a <- v2_grid(p,cfg)
  expect_equal(nrow(a),20L)
  expect_false(any(a$tree))
  expect_equal(sum(a$mask),10)
  p$anchor <- TRUE
  b <- v2_grid(p,cfg)
  expect_equal(sum(b$tree),5L)
  expect_true(all(!b$mask[b$tree] & b$cap[b$tree]==3000))
})

test_that("all 25 cross-period and ten within-period comparisons are equally weighted", {
  x <- c(a=.7,b=.3)
  y <- c(a=.4,c=.3,d=.3)
  js <- coefficient_agreement(x,y,k=2)$js_bits
  expect_equal(v2_js(x,y),js)
  expect_equal(v2_pairs(rep(list(x),5),rep(list(y),5)),js)
  expect_equal(v2_pairs(c(rep(list(x),4),list(y))),.4*js)
  expect_equal(v2_js(x,x),0)
  expect_equal(v2_js(x,c(z=1)),1)
  expect_true(is.na(v2_js(numeric(),x)))
})

test_that("the frozen design excludes evaluation keys and competing periods", {
  cfg <- yaml::read_yaml(here::here("config","runs","democracy_v2.yml"))$v2
  cfg$years <- c(1850,1860)
  cfg$anchors <- 1860
  meta <- data.frame(period=rep(c(1850,1860),each=100),htid=paste0("ht.",1:200),
                     ht_bib_key=as.character(1:200))
  meta$ht_bib_key[1] <- "101"
  a <- data.frame(period=1860,htid=meta$htid[101:122],bib=as.character(101:122),
                  role=c(rep("train",20),"test","calibrate"))
  m <- data.frame(a[rep(1:20,5),1:3],rep=rep(1:5,each=20),position=rep(1:20,5))
  d <- v2_design(meta,a,m,cfg)
  expect_false("ht.1" %in% d$draw$htid)
  expect_false(any(d$members$bib %in% d$draw$bib[d$draw$role!="train"]))
  expect_equal(anyDuplicated(d$members[c("period","rep","bib")]),0L)
  expect_equal(d$plan$previous[2],d$plan$following[1])
  m$bib[1] <- "121"
  expect_error(v2_design(meta,a,m,cfg))
})
