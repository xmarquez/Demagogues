# Runs before each render (see _quarto.yml). Turns the aggregate CSVs into the data files the charts read.
# A file is rebuilt only when its CSVs, or this script, have changed, so text edits render quickly.
if (.Platform$OS.type == "windows") invisible(Sys.setlocale("LC_CTYPE", ".UTF-8"))

# render.R builds a copy of this folder elsewhere and points back here with SITE_DATA
root <- Sys.getenv("SITE_DATA", "../data")
# The v4 and v5 tables, with the elastic net from the longer penalty search (penalty/tables.R)
results <- file.path(root, "corrected_20261222")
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
if (is_stale("data/explorer.js", results, c("performance", "support"))) {
  models <- read_table(results, "performance")
  support <- read_table(results, "support")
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
