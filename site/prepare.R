# Runs before each render (see _quarto.yml). Turns the aggregate CSVs into the data files the charts read.
# A file is rebuilt only when its CSVs, or this script, have changed, so text edits render quickly.
if (.Platform$OS.type == "windows") invisible(Sys.setlocale("LC_CTYPE", ".UTF-8"))

# render.R builds a copy of this folder elsewhere and points back here with SITE_DATA
root <- Sys.getenv("SITE_DATA", "../data")
# Corrected v4 and v5 tables and the v6 refit (penalty/tables.R and v6/refit_report.R)
results <- file.path(root, "corrected_20261222")
# The same models' -ism words, ranked among themselves (isms/tables.R)
isms <- file.path(root, "isms_20261222")
# Authority, authoritarian and authoritarianism (authority/tables.R)
authority <- file.path(root, "authority_20261223")
# Democracy, liberty and freedom with their related words hidden (families/tables.R)
families <- file.path(root, "families_20261223")
dir.create("data", showWarnings = FALSE)

read_table <- \(dir, name) read.csv(file.path(dir, paste0(name, ".csv")), fileEncoding = "UTF-8", na.strings = "")

# Compact form: one entry per key, holding parallel vectors
pack <- function(d, key, fields) {
  lapply(split(d[fields], key), \(z) unname(lapply(z, unname)))
}

write_js <- function(x, variable, file) {
  json <- as.character(jsonlite::toJSON(x, digits = 8, na = "null", dataframe = "rows", auto_unbox = variable == "SITE"))
  # No private paths on a public site
  stopifnot(!grepl("/nfs/scratch", json))
  writeLines(enc2utf8(paste0("window.", variable, " = ", json, ";")), file, useBytes = TRUE)
  message("Wrote ", file)
}

is_stale <- function(file, dir, tables) {
  inputs <- c("prepare.R", file.path(dir, paste0(tables, ".csv")))
  stopifnot(file.exists(inputs))
  !file.exists(file) || any(file.mtime(inputs) > file.mtime(file))
}

source("defaults.R", encoding = "UTF-8")
write_js(defaults, "SITE", "data/defaults.js")

# How many top words two models share in a decade, averaged over pairs of DIFFERENT training draws. A model is compared
# with itself in the same way, which shows how much its list changes with the sample alone.
# Returns, for the top 10, 25 and 50, one value per pair of models in the order ee es eb et ss sb st bb bt tt, and each
# model's shortest list (a few early elastic nets have fewer than 50 positive words).
list_agreement <- function(d, tags = names(readers)) {
  lists <- factor(paste(d$tag, d$draw), paste(rep(tags, each = 5), 1:5))
  word <- match(d$word, unique(d$word))
  shared <- function(k) {
    top <- matrix(0, max(word), nlevels(lists))
    top[cbind(word, as.integer(lists))[d$rank <= k, , drop = FALSE]] <- 1
    m <- crossprod(top)
    m[row(m) %% 5 == col(m) %% 5] <- NA
    unlist(lapply(1:4, \(a) sapply(a:4, \(b) round(mean(m[5 * a - 4:0, 5 * b - 4:0], na.rm = TRUE), 1))))
  }
  c(lapply(c(top10 = 10, top25 = 25, top50 = 50), shared), list(shortest = sapply(split(table(lists), rep(1:4, each = 5)), min)))
}

# Word explorer. The other two files have the results with related words hidden, one for each group of words in defaults.R.
# The page loads them only when a reader asks for them.
explorer_data <- function(models, support, rankings) {
  agreement <- lapply(split(rankings, paste(rankings$target, rankings$year, rankings$pos)), \(d) unname(list_agreement(d)))

  # Draws in which a word made the shorter lists too
  id <- \(d) paste(d$target, d$year, d$tag, d$pos, d$word)
  for (k in c(10, 25)) {
    support[[paste0("top", k)]] <- as.vector(table(factor(id(rankings[rankings$rank <= k, ]), id(support))))
  }
  stopifnot(identical(as.vector(table(factor(id(rankings), id(support)))), as.integer(support$draws)))
  stopifnot(
    !anyDuplicated(models[c("target", "year", "tag")]),
    all(support$target != support$word),
    all(is.finite(models$ap))
  )
  words <- pack(
    support,
    paste(support$target, support$year, support$tag, support$pos),
    c("word", "draws", "median_rank", "mass", "top10", "top25")
  )
  list(models = models, words = words, agreement = agreement)
}
tables <- c("performance", "support", "rankings")
output <- "data/explorer.js"
if (is_stale(output, results, tables) | is_stale(output, isms, tables[-1]) | is_stale(output, authority, tables)) {
  read_all <- \(name, dirs) do.call(rbind, lapply(dirs, read_table, name = name))
  write_js(explorer_data(read_all("performance", c(results, authority)), read_all("support", c(results, isms, authority)),
                         read_all("rankings", c(results, isms, authority))), "DB", output)
}
tables <- paste0("family_", tables)
hidden_results <- c(families, authority)
for (i in 1:2) {
  output <- paste0("data/explorer-family-", i, ".js")
  if (is_stale(output, hidden_results[i], tables)) {
    data <- do.call(explorer_data, lapply(tables, read_table, dir = hidden_results[i]))
    stopifnot(setequal(data$models$target, defaults$words$groups[[i]]))
    write_js(data, paste0("FAMILY", i), output)
  }
}

# Conditional prediction
if (is_stale("data/conditional.js", results, c("conditional", "masked", "context_words", "masked_words"))) {
  context <- rbind(
    transform(read_table(results, "conditional"), mask = "exact"),
    transform(read_table(results, "masked"), mask = "family")
  )
  terms <- rbind(
    transform(read_table(results, "context_words"), mask = "exact"),
    transform(read_table(results, "masked_words"), mask = "family")
  )
  stopifnot(nrow(context) > 0, nrow(terms) > 0)
  terms <- pack(terms, paste(terms$mask, terms$year, terms$term, terms$kind), c("word", "weight"))
  write_js(list(context = context, terms = terms), "DB", "data/conditional.js")
}

# Shared books. The 20-decade report retains the six frozen pilot samples.
refit <- file.path(root, "shared20_20261222")
tables <- c("performance", "similarity", "transfer", "gaps")
output <- "data/shared-books.js"
if (is_stale(output, refit, c(tables, "rankings", "support", "design"))) {
  shared <- setNames(lapply(tables, \(x) read_table(refit, x)), tables)
  shared$design <- read_table(refit, "design")[c("year", "frame", "eligible")]
  support <- subset(read_table(refit, "support"), mask == "pair")
  shared$leaders <- lapply(
    split(support, paste(support$frame, support$year, support$target, support$other)),
    \(z) head(z[c("word", "draws")], 12)
  )

  # A word counts once per draw in which BOTH separate fits rank it in the top 50.
  # Intersecting the five-draw summary lists would give spurious matches.
  ranks <- subset(read_table(refit, "rankings"), mask %in% c("shared","strict"),
                  select = c(frame, year, draw, mask, target, word, rank))
  n <- nrow(shared$design)
  stopifnot(!anyDuplicated(ranks[c("frame", "year", "draw", "mask", "target", "word")]),
            all(ranks$rank <= 50), setequal(unique(shared$design$year), seq(1820,2010,10)),
            n == 60, nrow(shared$similarity) == 18*n, nrow(shared$gaps) == 4*n,
            nrow(shared$performance) == 15*n, nrow(shared$transfer) == 12*n, length(shared$leaders) == 6*n)
  keys <- c("frame", "year", "mask", "target", "other")
  same <- subset(shared$similarity, comparison == "matched")
  matched <- merge(same[keys], ranks, by = c("frame", "year", "mask", "target"))
  names(ranks)[names(ranks)=="target"] <- "other"
  matched <- merge(matched, ranks, by = c("frame", "year", "mask", "draw", "other", "word"))
  lists <- split(matched, do.call(paste, matched[keys]))
  for (i in seq_len(nrow(same))) {
    key <- do.call(paste, same[i, keys])
    stopifnot(isTRUE(all.equal(NROW(lists[[key]]) / 5, same$overlap50[i])))
  }
  shared$common <- lapply(lists, function(z) {
    counts <- aggregate(list(draws = z$draw), list(word = z$word), length)
    counts$rank <- unname(tapply(z$rank.x + z$rank.y, z$word, mean)[counts$word])
    head(counts[order(-counts$draws, counts$rank, counts$word, method = "radix"), c("word", "draws")], 12)
  })
  write_js(shared, "DB", output)
}
