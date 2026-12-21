# Runs before each render (see _quarto.yml). Turns the aggregate CSVs into the data files the charts read.
# A file is rebuilt only when its CSVs, or this script, have changed, so text edits render quickly.
if (.Platform$OS.type == "windows") invisible(Sys.setlocale("LC_CTYPE", ".UTF-8"))

# render.R builds a copy of this folder elsewhere and points back here with SITE_DATA
root <- Sys.getenv("SITE_DATA", "../data")
v4 <- file.path(root, "v4_20261221")
v5 <- file.path(root, "v5_20261221")
v6 <- file.path(root, "v6_20261222")
dir.create("data", showWarnings = FALSE)

read_table <- \(dir, name) read.csv(file.path(dir, paste0(name, ".csv")), fileEncoding = "UTF-8", na.strings = "")

# Compact form: one entry per key, holding parallel vectors
pack <- function(d, key, fields) {
  lapply(split(d[fields], key), \(z) unname(lapply(z, unname)))
}

write_js <- function(x, variable, file) {
  json <- as.character(jsonlite::toJSON(x, digits = 8, na = "null", dataframe = "rows", auto_unbox = variable == "SITE"))
  # Only aggregates belong on a public site
  stopifnot(!grepl("/nfs/scratch|\"htid\"|\"bib\"", json))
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

# Word explorer
if (is_stale("data/explorer.js", v5, c("performance", "support"))) {
  models <- read_table(v5, "performance")
  support <- read_table(v5, "support")
  stopifnot(
    !anyDuplicated(models[c("target", "year", "tag")]),
    all(support$target != support$word),
    all(is.finite(models$ap))
  )
  words <- pack(
    support,
    paste(support$target, support$year, support$tag, support$pos),
    c("word", "draws", "median_rank", "mass")
  )
  write_js(list(models = models, words = words), "DB", "data/explorer.js")
}

# Conditional prediction
if (is_stale("data/conditional.js", v4, c("conditional", "masked", "context_words", "masked_words"))) {
  context <- rbind(
    transform(read_table(v4, "conditional"), mask = "exact"),
    transform(read_table(v4, "masked"), mask = "family")
  )
  terms <- rbind(
    transform(read_table(v4, "context_words"), mask = "exact"),
    transform(read_table(v4, "masked_words"), mask = "family")
  )
  stopifnot(nrow(context) > 0, nrow(terms) > 0)
  terms <- pack(terms, paste(terms$mask, terms$year, terms$term, terms$kind), c("word", "weight"))
  write_js(list(context = context, terms = terms), "DB", "data/conditional.js")
}

# Shared books
tables <- c("design", "performance", "similarity", "transfer", "diversity", "shares", "groups", "stability")
if (is_stale("data/shared-books.js", v6, c(tables, "support"))) {
  shared <- setNames(lapply(tables, \(x) read_table(v6, x)), tables)
  pairs <- subset(read_table(v6, "support"), mask == "pair")
  shared$leaders <- lapply(
    split(pairs, paste(pairs$frame, pairs$year, pairs$target, pairs$other)),
    \(z) head(z[c("word", "draws", "median_rank")], 12)
  )
  stopifnot(length(shared$leaders) > 0)
  write_js(shared, "DB", "data/shared-books.js")
}
