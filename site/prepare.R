# Runs before each render (see _quarto.yml). Turns the aggregate CSVs into the data files the charts read.
# A file is rebuilt only when its CSVs, or this script, have changed, so text edits render quickly.
if (.Platform$OS.type == "windows") invisible(Sys.setlocale("LC_CTYPE", ".UTF-8"))

# render.R builds a copy of this folder elsewhere and points back here with SITE_DATA
root <- Sys.getenv("SITE_DATA", "../data")
# Corrected v4 and v5 tables and the v6 refit (penalty/tables.R and v6/refit_report.R)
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

# Shared books. The sampling frame is unchanged. All model outputs come from the refit.
pilot <- file.path(root, "v6_20261222")
refit <- file.path(results, "v6")
tables <- c("performance", "similarity", "transfer")
output <- "data/shared-books.js"
if (is_stale(output, refit, c(tables, "rankings", "support")) | is_stale(output, pilot, "design")) {
  shared <- setNames(lapply(tables, \(x) read_table(refit, x)), tables)
  shared$design <- read_table(pilot, "design")[c("year", "frame", "eligible")]
  shared$similarity <- shared$similarity[c("year", "frame", "target", "other", "js_bits", "cosine", "overlap50")]
  support <- subset(read_table(refit, "support"), mask == "pair")
  shared$leaders <- lapply(
    split(support, paste(support$frame, support$year, support$target, support$other)),
    \(z) head(z[c("word", "draws")], 12)
  )

  # A word counts once per draw in which BOTH separate fits rank it in the top 50.
  # Intersecting the five-draw summary lists would give spurious matches.
  ranks <- subset(read_table(refit, "rankings"), mask == "shared",
                  select = c(frame, year, draw, target, word, rank))
  stopifnot(!anyDuplicated(ranks[c("frame", "year", "draw", "target", "word")]),
            all(ranks$rank <= 50), nrow(shared$design) == 18, nrow(shared$similarity) == 54,
            nrow(shared$performance) == 216, nrow(shared$transfer) == 216, length(shared$leaders) == 108)
  keys <- c("frame", "year", "target", "other")
  matched <- merge(shared$similarity[keys], ranks, by = c("frame", "year", "target"))
  names(ranks)[4] <- "other"
  matched <- merge(matched, ranks, by = c("frame", "year", "draw", "other", "word"))
  lists <- split(matched, do.call(paste, matched[keys]))
  for (i in seq_len(nrow(shared$similarity))) {
    key <- do.call(paste, shared$similarity[i, keys])
    stopifnot(isTRUE(all.equal(NROW(lists[[key]]) / 5, shared$similarity$overlap50[i])))
  }
  shared$common <- lapply(lists, function(z) {
    counts <- aggregate(list(draws = z$draw), list(word = z$word), length)
    counts$rank <- unname(tapply(z$rank.x + z$rank.y, z$word, mean)[counts$word])
    head(counts[order(-counts$draws, counts$rank, counts$word, method = "radix"), c("word", "draws")], 12)
  })
  write_js(shared, "DB", output)
}
