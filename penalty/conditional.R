# The v4 conditional experiment with a longer penalty path. The reading, sampling and
# bootstrap helpers come from the frozen v4 script. conditional_case() repeats its
# case() and changes only the path and the scoring of two choices per model.
setwd("v4root")
script <- parse("v4/conditional.R")
stopifnot(identical(script[[length(script)]][[1]], as.name("pair")))
for (e in script[-length(script)]) eval(e)
setwd(home)
family_mask <- study == "masked"
conditional_case <- function(index) {
  year <- years[index %% 6 + 1]
  k <- index %/% 6
  term <- terms[k + 1]
  name <- sprintf("%s-%d-%s", study, year, term)
  if (done(name)) return(name)
  spec <- plan[plan$year == year & plan$term == term, ]
  if (!all(spec$supported)) return("insufficient")
  set.seed(317100L + index)
  old <- setwd("v4root")
  a <- read_pool(year, k)
  r <- a$r
  mask <- bitwShiftL(1L, k)
  ca <- which(r$role == 2)
  te <- which(r$role == 3)
  pos <- which(r$role == 1 & r$yes == 1)
  neg <- which(r$role == 1 & r$yes == 0)
  tr <- c(pos, pick(neg, min(3 * length(pos), length(neg))))
  sy <- r$yes[tr] == 1
  cy <- r$yes[ca] == 1
  ty <- r$yes[te] == 1
  b <- read_pool(year, 10)
  setwd(old)
  eligible <- bitwAnd(b$r$mask, mask) == 0
  bg <- c(pick(which(eligible & b$r$yes == 1), sum(sy)), pick(which(eligible & b$r$yes == 0), sum(!sy)))
  stopifnot(all(b$r$yes[bg] == sy), !any(c(r$bib[tr], b$r$bib[bg]) %in% r$bib[c(ca, te)]))
  yes <- a$x[tr, , drop = FALSE]
  no <- b$x[bg, , drop = FALSE]
  rm(b)
  counts <- c(Matrix::colSums(yes), Matrix::colSums(no))
  freq <- rowsum(matrix(counts), names(counts), reorder = FALSE)
  terms0 <- rownames(freq)
  vocab <- head(terms0[order(-freq[, 1], terms0, method = "radix")], 10000)
  vocab <- setdiff(vocab, c("democracy", term, terms0[freq[, 1] < 5]))
  if (family_mask) vocab <- vocab[!startsWith(vocab, "democra")]
  yes <- align_test(yes, vocab)
  no <- align_test(no, vocab)
  valid <- align_test(a$x[ca, , drop = FALSE], vocab)
  test <- align_test(a$x[te, , drop = FALSE], vocab)
  rm(a)
  gc()
  p <- length(vocab)
  path <- extend_path(28L, .025, 24L)
  fit <- function(kind) {
    joint <- kind %in% c("pooled", "interaction")
    x <- if (joint) rbind(no, yes) else if (kind == "separate") yes else no
    y <- if (joint) c(sy, sy) else sy
    penalty <- rep(1, p)
    if (joint) {
      x <- cbind(x, flag = rep(0:1, each = length(sy)))
      penalty <- c(penalty, 0)
      if (kind == "interaction") {
        x <- cbind(x, rbind(sparseMatrix(i = integer(), j = integer(), x = numeric(), dims = dim(no)), yes))
        penalty <- c(penalty, rep(2, p))
      }
    }
    m <- glmnet(x, y * 1L, family = "binomial", alpha = .1, nlambda = path$n, lambda.min.ratio = path$ratio,
                standardize = FALSE, penalty.factor = penalty)
    base <- as.matrix(m$beta[seq_len(p), , drop = FALSE])
    adj <- if (kind == "interaction") as.matrix(m$beta[p + 1L + seq_len(p), , drop = FALSE]) else 0 * base
    const <- m$a0 + if (joint) as.numeric(m$beta[p + 1, ]) else 0
    effective <- base + adj
    cal <- apply(sweep(as.matrix(valid %*% effective), 2, const, "+"), 2, function(s) ap(cy, s))
    steps <- pick_steps(cal, 28L)
    one <- function(h) list(score = as.numeric(test %*% effective[, h]) + const[h],
                            beta = setNames(effective[, h], vocab), change = setNames(adj[, h], vocab))
    list(picks = data.frame(method = kind, pick = names(steps), step = steps, path = length(cal),
                            lambda = m$lambda[steps], cal_ap = cal[steps], code = m$jerr, row.names = NULL),
         chosen = lapply(steps, one), cal = cal)
  }
  kinds <- c("absent", "separate", "pooled", "interaction")
  fits <- setNames(lapply(kinds, fit), kinds)
  # Give both choices the same bootstrap samples, which are also the published ones.
  state <- .Random.seed
  scores <- do.call(rbind, lapply(c("original", "extended"), function(k) {
    .Random.seed <<- state
    s <- compare(ty, lapply(fits, function(f) f$chosen[[k]]$score), r$bib[te])
    data.frame(year, term, mask = family_mask, pick = k, s, row.names = NULL)
  }))
  picks <- do.call(rbind, lapply(fits, "[[", "picks"))
  scores <- merge(scores, picks, by = c("method", "pick"))
  keep <- function(b) b[b != 0]
  message(name, " steps ", paste(picks$step, collapse = " "), " of ", max(picks$path))
  save_ok(list(scores = scores, cal = lapply(fits, "[[", "cal"),
               weights = lapply(fits, function(f) lapply(f$chosen, function(z) lapply(z[-1], keep)))), name)
}
pair(2L * id + 0:1, conditional_case)
