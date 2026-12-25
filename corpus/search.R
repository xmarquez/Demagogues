# Search the corpus index from R. Needs the VUW network or VPN, and an SSH key for the cluster. If your user name there differs from the one on
# this computer, set the environment variable CORPUS_HOST to name@raapoi.vuw.ac.nz.
#   source("corpus/search.R")
# See corpus/README.md for what the columns mean and how to use the results safely.

library(dplyr)
library(ggplot2)
source(here::here("cluster_resources.R"))

# The run folder of each language's index
index_folders <- c(en = "corpus-20261223", fr = "corpus-20261225-fr", de = "corpus-20261225-de")

#' Send one request to an index on the cluster.
#'
#' The answer comes back as a compressed file. Each request runs as a short cluster job.
#' @param request Named list, as described at the top of corpus/search.py.
#' @param language Which index: "en", "fr" or "de".
#' @param quiet Hide the search's own messages?
#' @return A tibble.
ask_index <- function(request, language = "en", quiet = FALSE) {
  if (!isTRUE(language %in% names(index_folders))) stop('language must be "en", "fr" or "de"', call. = FALSE)
  code <- Sys.getenv("CORPUS_SEARCH", "search") # the folder of search scripts there, so that new ones can be tested first
  host <- Sys.getenv("CORPUS_HOST", "raapoi.vuw.ac.nz")
  use <- filter(corpus_search_resources(), stage == request$ask)
  request <- request[!vapply(request, is.null, logical(1))]
  for (name in intersect(c("words", "within"), names(request))) request[[name]] <- I(request[[name]])
  files <- tempfile(c("ask", "answer", "messages"), fileext = c(".json", ".csv.gz", ".txt"))
  on.exit(unlink(files))
  writeLines(jsonlite::toJSON(request, auto_unbox = TRUE), files[1], useBytes = TRUE)
  command <- sprintf(paste(
    "cd /nfs/scratch/$USER/%s && CORPUS_LANGUAGE=%s PYTHONPATH=%s:worksets PYTHONDONTWRITEBYTECODE=1 DUCKDB_MEMORY=%dGB",
    "srun --quiet -J search -p %s -c %d --mem=%dG -t %d apptainer exec --bind /nfs/scratch corpus.sif python3 %s/search.py"),
    index_folders[[language]], language, code, use$gib - 2L, use$partition, use$cpus, use$gib, use$minutes, code)
  status <- system2("ssh", c("-o", "BatchMode=yes", host, shQuote(command)), stdin = files[1], stdout = files[2], stderr = files[3])
  said <- readLines(files[3], warn = FALSE, encoding = "UTF-8")
  if (status != 0) stop("The search failed:\n", paste(utils::tail(said, 5), collapse = "\n"), call. = FALSE)
  if (!quiet && length(said)) message(paste(said, collapse = "\n"))
  text <- c("word", "htid", "record", "label", "title", "author", "imprint", "date_warning", "date_confidence", "serial_type", "part")
  text <- intersect(text, names(readr::read_csv(files[2], n_max = 0, show_col_types = FALSE)))
  types <- do.call(readr::cols, c(setNames(as.list(rep("c", length(text))), text), .default = "?"))
  found <- readr::read_csv(files[2], col_types = types, na = "", guess_max = 1e5, progress = FALSE)
  # With no rows to go by, readr would call every other column text, and sums on them would fail
  if (nrow(found)) found else mutate(found, across(!any_of(text), as.numeric))
}

#' Which books contain a word?
#'
#' @param words One or more single words, in any capitalisation. With several, only volumes that have them all.
#' @param from,to First and last year, using the corrected dates.
#' @param serials "exclude" keeps volumes marked as books. "include" adds serials and repeating sets, and "only" keeps just those.
#' @param part "main" is the set the finished studies draw on. "all" adds volumes their date filter left out.
#' @param min_date_confidence "low" keeps everything. "medium" and "high" drop doubtful dates.
#' @param within Search only these HathiTrust volume IDs, or a saved list such as "democracy-2026-07". An empty vector finds nothing.
#' @param limit,order Return at most this many volumes, by "year" or in a fixed "random" order. With order "records", `limit` counts catalogue
#'   records instead, drawn at random, and returns every matching volume of each.
#' @param long_s Also count misread spellings in volumes from before 1820 (1950 in German)? Scanners often read the long s as f ("defpotifm") or kept the old
#'   letter. In German, s for f is tried too. Spellings that are real words, such as "wife" for "wise", are left out. A message lists what was added. Counts of pages can be
#'   slightly high, because two spellings can share a page.
#' @param language "en", "fr" or "de". Only the English index has a supplement and saved lists, so `part` makes no difference in the others.
#' @return One row per volume: ID, year, date details, catalogue details, and pages and occurrences of each word.
find_books <- function(words, from = NULL, to = NULL, serials = "exclude", part = "main", min_date_confidence = "low", within = NULL,
                       limit = NULL, order = "year", long_s = FALSE, language = "en") {
  ask_index(list(ask = "books", words = words, from = from, to = to, serials = serials, part = part,
                 min_date_confidence = min_date_confidence, within = within, limit = limit, order = order,
                 long_s = long_s), language) |>
    mutate(link = paste0("https://babel.hathitrust.org/cgi/pt?id=", htid), .after = htid)
}

#' How widely and how often is a word used over time?
#'
#' Every share is out of the same filtered volumes that the word was counted in. A record counts once in each period.
#' @inheritParams find_books
#' @param every Years to group together, starting from years divisible by it.
#' @return One row per word and period: counts, totals (`all_*`, where `all_language_pages` are the pages in that language), `share_volumes`, `share_records`, `share_pages`, `per_million` words and
#'   `per_volume`, the average number of uses in the volumes that have the word.
word_history <- function(words, from = 1700, to = 2019, every = 1, serials = "exclude", part = "main", min_date_confidence = "low",
                         within = NULL, long_s = FALSE, language = "en") {
  ask_index(list(ask = "history", words = words, from = from, to = to, serials = serials, part = part,
                 min_date_confidence = min_date_confidence, within = within, every = every, long_s = long_s), language) |>
    rename(any_of(c(all_language_pages = "all_english_pages"))) |>
    mutate(share_volumes = volumes / all_volumes, share_records = records / all_records, share_pages = match_pages / all_language_pages,
           per_million = 1e6 * occurrences / all_words, per_volume = if_else(volumes > 0, occurrences / volumes, NA_real_))
}

#' Earliest recorded uses in this collection.
#'
#' Doubtful dates are marked, not removed. Check the page images before citing one.
#' @inheritParams find_books
#' @param n How many volumes.
#' @return As [find_books()], earliest first, with `doubtful` TRUE if the date has a warning or low confidence.
first_uses <- function(words, n = 20, from = 1700, serials = "exclude", part = "main", min_date_confidence = "low", long_s = FALSE,
                       language = "en") {
  find_books(words, from = from, serials = serials, part = part, min_date_confidence = min_date_confidence, limit = n,
             long_s = long_s, language = language) |>
    mutate(doubtful = date_confidence == "low" | !is.na(date_warning), .after = year)
}

#' Pages with every word on them.
#'
#' Finds the volumes in the index, then opens their files. Each volume takes a fraction of a second, so set `limit` for common words:
#' it takes a random sample.
#' @inheritParams find_books
#' @param limit,order Open at most this many volumes, drawn at "random". With order "records", at most this many catalogue records, with every
#'   matching volume of each.
#' @return One row per page: volume, year, title, page number in the scan (`seq`), whether it has at least three sentences (`usable`), the count of
#'   each word, and a link to the page.
find_pages <- function(words, from = NULL, to = NULL, limit = 2000, serials = "exclude", part = "main", min_date_confidence = "low",
                       within = NULL, long_s = FALSE, order = "random", language = "en") {
  ask_index(list(ask = "pages", words = words, from = from, to = to, serials = serials, part = part,
                 min_date_confidence = min_date_confidence, within = within, limit = limit, order = order,
                 long_s = long_s), language) |>
    mutate(link = paste0("https://babel.hathitrust.org/cgi/pt?id=", htid, "&seq=", seq))
}

#' Plot the share of volumes with a word, and its frequency.
#'
#' Faint dots are single years. Lines are five-year averages, weighted by the size of each year.
#' @param x From [word_history()], by year. To compare books rather than words, bind several together with a `series` factor. Up to three lines.
#' @param from,to First and last year to show. The collection has few books before 1800 and after 2009.
#' @param measures Named vector of panels: names are columns of counts, as `count/total`, and values are panel titles.
#' @return A ggplot.
plot_history <- function(x, from = 1800, to = 2009, measures = c("volumes/all_volumes" = "Share of volumes with the word (%)",
                                                                 "occurrences/all_words" = "Uses per million words")) {
  if (!"series" %in% names(x)) x <- mutate(x, series = factor(word, unique(word)))
  scale <- c("volumes/all_volumes" = 100, "records/all_records" = 100, "match_pages/all_language_pages" = 100, "occurrences/all_words" = 1e6)
  five <- function(v, year) vapply(year, \(y) sum(v[abs(year - y) <= 2]), numeric(1))
  long <- lapply(names(measures), \(m) {
    part <- strsplit(m, "/")[[1]]
    x |> arrange(series, year) |> mutate(value = scale[[m]] * .data[[part[1]]] / .data[[part[2]]],
      line = scale[[m]] * five(.data[[part[1]]], year) / five(.data[[part[2]]], year), panel = measures[[m]], .by = series) |>
      select(series, year, value, line, panel)
  }) |> bind_rows() |> filter(year >= from, year <= to) |> mutate(panel = factor(panel, measures))
  ggplot(long, aes(year, colour = series)) +
    geom_point(aes(y = value), size = 0.7, alpha = 0.3) +
    geom_line(aes(y = line), linewidth = 0.8) +
    facet_wrap(vars(panel), ncol = 1, scales = "free_y") +
    scale_colour_manual(values = c("#257de0", "#f47230", "#00b894"), name = NULL) +
    scale_y_continuous(limits = c(0, NA), expand = expansion(c(0, 0.06))) +
    scale_x_continuous(breaks = seq(1700, 2020, 20), expand = expansion(0.01)) +
    labs(x = NULL, y = NULL) +
    theme_minimal(base_size = 12) +
    theme(legend.position = if (n_distinct(long$series) > 1) "top" else "none", legend.justification = "left",
          panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(), panel.grid.major.y = element_line(colour = "#e6e6e6"),
          strip.text = element_text(hjust = 0, face = "bold", colour = "#191919"), axis.text = element_text(colour = "#666666"),
          plot.title.position = "plot", plot.subtitle = element_text(colour = "#666666"), plot.caption = element_text(colour = "#666666", hjust = 0))
}
