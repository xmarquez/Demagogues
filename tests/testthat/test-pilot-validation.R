source(here::here("R", "pilot_validation.R"))
source(here::here("R", "performance_functions.R"))

test_that("positive probabilities are scored in the right direction within groups", {
  f <- factor(c(FALSE, TRUE, FALSE, TRUE), levels = c(FALSE, TRUE))
  p <- tibble(truth = f, class = f, estimate = c(.01, .99, .01, .99), htid = c(1,1,2,2))
  b <- binary_metrics(group_by(p, htid))
  expect_equal(b$.estimate[b$.metric == "mn_log_loss"], rep(-log(.99), 2))
  expect_equal(b$.estimate[b$.metric == "pr_auc"], c(1, 1))
  p$truth <- p$class <- factor(as.integer(f) - 1L)
  p$estimate <- 1 - p$estimate
  b <- binary_metrics(p)
  expect_equal(b$.estimate[b$.metric == "mn_log_loss"], -log(.01))
})

test_that("bibliographic records cannot cross roles, even between periods", {
  d <- data.frame(htid = letters[1:4], bib = c(1,1,2,3), period = c(1790,1830,1830,1940),
                  role = c("train","train","calibrate","test"))
  expect_identical(check_book_roles(d), d)
  d$bib[4] <- 1
  expect_error(check_book_roles(d))
  d$bib[4] <- NA
  expect_error(check_book_roles(d))
})

test_that("cutoff respects ties, scores unseen pages and handles no hits", {
  truth <- c(TRUE, TRUE, FALSE, FALSE, TRUE, FALSE)
  cal <- c(.8, .6, .6, .1, .4, .2)
  expect_equal(pilot_cutoff(truth, cal), .4)
  expect_equal(pilot_cutoff(truth, rep(.5, 6)), .5)
  expect_error(pilot_cutoff(rep(FALSE, 6), cal))
  scores <- pilot_metrics(truth, rep(.01, 6), truth, cal)
  expect_equal(scores$f1, 0)
  expect_true(is.na(scores$precision))
  expect_equal(scores$ap, mean(truth))
})

test_that("only observed training features enter the vocabulary", {
  x <- Matrix::Matrix(matrix(c(100, 0, 1, 3), nrow = 1,
                            dimnames = list(NULL, c("democracy_nn","heldout","party_nn","democratic_jj"))),
                      sparse = TRUE)
  expect_equal(pilot_vocab(x, 3), c("democratic_jj","party_nn"))
  expect_equal(pilot_vocab(x, 3, TRUE), "party_nn")
})

test_that("matched weighting excludes all unused columns before computing marginals", {
  source(here::here("R", "modeling_functions.R"))
  df <- quanteda::dfm(quanteda::tokens(c("alpha beta beta democracy_nn",
                                         "alpha alpha extra extra extra extra")))
  feat <- quanteda::dictionary(list(democracy = "democracy_nn"))
  vocab <- c("alpha", "beta")
  expected <- dfm_ppmi(df[, vocab])
  actual <- get_x_eval(df, df, feat, weight = "ppmi", reference_dfm = df, predictors = vocab)
  expect_equal(as.matrix(actual), as.matrix(expected))
})

test_that("changing the target hides all of its tags and keeps other nouns and relatives", {
  x <- Matrix::Matrix(matrix(5:1, nrow = 1, dimnames = list(NULL,
    c("liberty_nn","liberty_jj","freedom_nnp","democracy_nn","liberties_nns"))), sparse = TRUE)
  expect_equal(pilot_vocab(x, 5, target = "liberty"),
               c("freedom_nnp","democracy_nn","liberties_nns"))
  expect_equal(pilot_vocab(x, 5, target = "freedom"),
               c("liberty_nn","liberty_jj","democracy_nn","liberties_nns"))
  expect_error(pilot_vocab(x, 5, TRUE, target = "liberty"))
})
