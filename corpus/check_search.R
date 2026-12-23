# Check the search functions against counts made by other programs. Takes about a minute: Rscript corpus/check_search.R [1-4 ...]
suppressPackageStartupMessages(source("corpus/search.R"))
same <- function(what, got, want) {
  ok <- isTRUE(all.equal(got, want, check.attributes = FALSE))
  cat(if (ok) "same  " else "DIFFER", what, "\n")
  if (!ok) print(list(got = got, want = want))
  ok
}
checks <- list(
  # Volume counts from the authority scans, as printed by corpus/check.py
  \() {
    h <- word_history(c("authority", "authoritarianism", "liberty", "freedom", "democracy"), from = NULL, to = NULL,
                      serials = "include", every = 5000)
    c(same("volumes with five words, against the scan", h$volumes, c(4387361, 171200, 2915190, 4014498, 1577842)),
      same("volumes in the main set", unique(h$all_volumes), 6825063))
  },
  # The same question asked two ways, for one decade
  \() {
    b <- find_books("Despotism", from = 1790, to = 1799)
    h <- word_history("despotism", from = 1790, to = 1799, every = 10)
    y <- word_history("despotism", from = 1790, to = 1799)
    c(same("books against history", c(nrow(b), n_distinct(b$record), sum(b$occurrences), sum(b$match_pages)),
           c(h$volumes, h$records, h$occurrences, h$match_pages)),
      same("ten years against one decade", c(sum(y$volumes), sum(y$all_words), sum(y$occurrences)), c(h$volumes, h$all_words, h$occurrences)),
      same("only the years and types asked for", c(range(b$year), unique(b$serial_type), unique(b$part)), c("1790", "1799", "book", "main")))
  },
  # Pages opened from the original files against the index
  \() {
    b <- find_books("aristocracy", from = 1850, to = 1859, limit = 150, order = "random")
    p <- find_pages("aristocracy", from = 1850, to = 1859, limit = 150)
    p <- summarise(p, match_pages = n(), usable_pages = sum(usable), occurrences = sum(aristocracy), .by = htid)
    x <- inner_join(b, p, by = "htid")
    c(same("volumes opened", nrow(p), nrow(b)), same("pages, usable pages and occurrences in each volume",
      c(x$match_pages.x, x$usable_pages.x, x$occurrences.x), c(x$match_pages.y, x$usable_pages.y, x$occurrences.y)))
  },
  # Books known from the author's own work on the word, accents, a list of volumes and bad requests
  \() {
    f <- first_uses("authoritarianism", n = 40, serials = "exclude")
    w <- find_books("democracy", within = f$htid, serials = "include")
    bad <- tryCatch(find_books("civil society"), error = conditionMessage)
    c(same("Spear (1857) and Davis (1860) found", c("loc.ark:/13960/t24b47z00", "hvd.hwqrqh") %in% f$htid, c(TRUE, TRUE)),
      same("a list of volumes keeps to the list", all(w$htid %in% f$htid) && nrow(w) > 0, TRUE),
      same("a word with an accent", nrow(find_books("doćios", part = "all", serials = "include")) > 0, TRUE),
      same("no such word", nrow(find_books("zzqxv")), 0L), same("two words refused", grepl("single words", bad), TRUE))
  }
)
run <- as.integer(commandArgs(TRUE))
ok <- unlist(lapply(checks[if (length(run)) run else seq_along(checks)], \(f) f()))
cat(if (all(ok)) "PASSED\n" else "FAILED\n")
quit(status = as.integer(!all(ok)))
