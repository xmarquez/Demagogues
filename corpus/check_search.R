# Check the search functions against counts made by other programs. Takes a few minutes: Rscript corpus/check_search.R [1-7 ...]
# 6 is French and 7 is German. The numbers can run at the same time.
suppressPackageStartupMessages(source("corpus/search.R"))
same <- function(what, got, want) {
  ok <- isTRUE(all.equal(got, want, check.attributes = FALSE))
  cat(if (ok) "same  " else "DIFFER", what, "\n")
  if (!ok) print(list(got = got, want = want))
  ok
}
# French and German: totals counted directly from the index files after the build, then pages opened from the original files
other_language <- function(language, word, volumes, uses, all_volumes, spelling, misread, last_year) {
  h <- word_history(word, from = NULL, to = NULL, serials = "include", every = 5000, language = language)
  b <- find_books(word, from = 1780, to = 1849, limit = 150, order = "random", language = language)
  p <- find_pages(word, from = 1780, to = 1849, limit = 150, language = language)
  p <- summarise(p, match_pages = n(), usable_pages = sum(usable), occurrences = sum(.data[[word]]), .by = htid)
  x <- inner_join(b, p, by = "htid")
  old <- find_books(spelling, from = last_year - 40, to = last_year + 20, limit = 200, order = "random", long_s = TRUE, language = language)
  seen <- find_pages(spelling, from = last_year - 40, to = last_year + 20, limit = 200, long_s = TRUE, language = language)
  seen <- summarise(seen, pages = n(), uses = sum(.data[[spelling]]), .by = htid)
  y <- inner_join(old, seen, by = "htid")
  said <- character()
  long <- withCallingHandlers(word_history(spelling, 1700, 2009, 10, long_s = TRUE, language = language),
                              message = \(m) said <<- c(said, conditionMessage(m)))
  plain <- word_history(spelling, 1700, 2009, 10, language = language)
  f <- first_uses(word, n = 5, language = language)
  cat("     ", said)
  c(same(paste(language, "volumes, uses and all volumes"), c(h$volumes, h$occurrences, h$all_volumes), c(volumes, uses, all_volumes)),
    same("share of pages", h$share_pages, h$match_pages / h$all_language_pages),
    same("volumes opened", nrow(p), nrow(b)), same("pages, usable pages and occurrences in each volume",
      c(x$match_pages.x, x$usable_pages.x, x$occurrences.x), c(x$match_pages.y, x$usable_pages.y, x$occurrences.y)),
    same("with misread spellings, volumes and occurrences", c(nrow(y), y$occurrences), c(nrow(old), y$uses)),
    same("the expected misreading is added", any(grepl(misread, said)), TRUE),
    same("misread spellings only change years before the limit", c(all(long$occurrences >= plain$occurrences),
      sum(long$occurrences) > sum(plain$occurrences), identical(long$occurrences[long$year >= last_year], plain$occurrences[plain$year >= last_year])),
      c(TRUE, TRUE, TRUE)),
    same("first uses are in order", c(nrow(f), is.unsorted(f$year)), c(5, FALSE)))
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
    whole <- find_books("aristocracy", from = 1850, to = 1859, limit = 40, order = "records")
    each <- filter(find_books("aristocracy", from = 1850, to = 1859), record %in% whole$record)
    c(same("whole records drawn", c(n_distinct(whole$record), sort(whole$htid)), c(40, sort(each$htid))),
      same("volumes opened", nrow(p), nrow(b)), same("pages, usable pages and occurrences in each volume",
      c(x$match_pages.x, x$usable_pages.x, x$occurrences.x), c(x$match_pages.y, x$usable_pages.y, x$occurrences.y)))
  },
  # Two early books whose dates and pages have been checked, accents, a list of volumes and bad requests
  \() {
    f <- first_uses("authoritarianism", n = 40, serials = "exclude")
    w <- find_books("democracy", within = f$htid, serials = "include")
    bad <- tryCatch(find_books("civil society"), error = conditionMessage)
    c(same("Spear (1857) and Davis (1860) found", c("loc.ark:/13960/t24b47z00", "hvd.hwqrqh") %in% f$htid, c(TRUE, TRUE)),
      same("a list of volumes keeps to the list", all(w$htid %in% f$htid) && nrow(w) > 0, TRUE),
      same("a word with an accent", nrow(find_books("doćios", part = "all", serials = "include")) > 0, TRUE),
      same("no such word", nrow(find_books("zzqxv")), 0L), same("two words refused", grepl("single words", bad), TRUE),
      same("an empty list of volumes finds nothing", c(nrow(find_books("liberty", within = character())),
        nrow(find_pages("liberty", within = character())), nrow(word_history("liberty", within = character()))), c(0L, 0L, 0L)),
      {
        fixes <- readr::read_csv(here::here("corpus", "date_fixes.csv"), col_types = "ciic")
        fixed <- find_books("the", within = fixes$htid, serials = "include", part = "all")
        year <- fixes$catalogue_year[match(fixed$htid, fixes$htid)]
        same("doubtful labels use the catalogue's year", list(fixed$year, unique(fixed$date_confidence), nrow(fixed) > 90), list(year, "low", TRUE))
      },
      same("a limit of none finds nothing", nrow(find_books("liberty", limit = 0)), 0L))
  },
  # Misread spellings: the index against pages opened from the original files, which also show how far added page counts are out
  \() {
    b <- find_books("despotism", from = 1790, to = 1830, limit = 300, order = "random", long_s = TRUE)
    p <- find_pages("despotism", from = 1790, to = 1830, limit = 300, long_s = TRUE)
    p <- summarise(p, pages = n(), uses = sum(despotism), .by = htid)
    x <- inner_join(b, p, by = "htid")
    plain <- find_books("despotism", within = b$htid)
    cat("      pages counted twice:", sum(x$match_pages - x$pages), "of", sum(x$pages), "\n")
    c(same("volumes opened, with misread spellings", nrow(x), nrow(b)), same("occurrences in each volume", x$occurrences, x$uses),
      same("page counts never too low", all(x$match_pages >= x$pages), TRUE),
      same("some volumes found only by a misread spelling, all before 1820", nrow(plain) < nrow(b) &&
             max(b$year[!b$htid %in% plain$htid]) < 1820, TRUE),
      same("misread forests aren't counted as sorest", sum(find_books("sorest", to = 1819, long_s = TRUE)$occurrences) < 10000, TRUE),
      same("no change to a word without an s", word_history("democracy", 1780, 1829, 10, long_s = TRUE), word_history("democracy", 1780, 1829, 10)))
  },
  \() c(other_language("fr", "libert\u00e9", 912262, 27461428, 1115385, "despotisme", "defpotifme", 1820),
        same("an unknown language is refused", grepl("language must be", tryCatch(find_books("a", language = "it"), error = conditionMessage)), TRUE)),
  \() other_language("de", "freiheit", 915800, 17409799, 1359969, "herrschaft", "herrschast", 1950)
)
run <- as.integer(commandArgs(TRUE))
ok <- unlist(lapply(checks[if (length(run)) run else seq_along(checks)], \(f) f()))
cat(if (all(ok)) "PASSED\n" else "FAILED\n")
quit(status = as.integer(!all(ok)))
