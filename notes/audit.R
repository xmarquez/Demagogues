# Run from the project root with Rscript --vanilla notes/audit.R.
# Reads frozen archives and aggregate tables only. No targets store or cluster.
if (.Platform$OS.type == "windows") invisible(Sys.setlocale("LC_CTYPE", ".UTF-8"))
v2 <- "data/v2_20261220"
v4 <- "data/v4_20261221"
corrected <- "data/corrected_20261222"
read_table <- function(root, file) read.csv(file.path(root, paste0(file, ".csv")), fileEncoding = "UTF-8")
coverage <- read_table(v2, "coverage")
draws <- subset(read_table(v2, "metrics"), primary & !mask & engine == "elastic")
scores <- read_table(v4, "scores")
means <- read_table(v4, "performance")
longer <- subset(read_table(corrected, "performance"), target == "democracy" & tag == "elastic")
meta_file <- list.files("exports/confirm-20261220/archive", "^workset_meta_", full.names = TRUE)
stopifnot(length(meta_file) == 1)
m <- readRDS(meta_file)
stopifnot(nrow(m) == 1560224, !anyDuplicated(m$htid), !anyNA(m$ht_bib_key),
          all(nzchar(as.character(m$ht_bib_key))), all(m$lang == "eng"),
          all(m$rights_date_used2 <= m$rights_date_used),
          all(m$rights_date_used >= m$period & m$rights_date_used < m$period + 10))
years <- seq(1700, 2010, 10)
design <- function(prefix, y) {
  read.delim(sprintf("exports/v2-20261220/design/%s-%d.tsv", prefix, y), colClasses = "character")
}
volumes <- do.call(rbind, lapply(years, function(y) design("draw", y)))
i <- match(volumes$htid, m$htid)
stopifnot(!anyNA(i), !anyDuplicated(volumes$htid), all(volumes$period == m$period[i]),
          all(volumes$bib == as.character(m$ht_bib_key[i])),
          !anyDuplicated(unique(volumes[c("bib","role","period")])$bib),
          !anyDuplicated(volumes$bib[volumes$role != "train"]))
volumes$fmt <- m$bib_fmt[i]
print(table(volumes$fmt, volumes$role))
print(head(sort(table(m$pub_place[i]), decreasing = TRUE), 10))
cat("Frame keys", length(unique(m$ht_bib_key)), "selected keys", length(unique(volumes$bib)), "\n")
stopifnot(nrow(scores) == 640, nrow(draws) == 160, nrow(means) == 128,
          !anyDuplicated(draws[c("year","rep")]), all(scores$converged))
ledger <- do.call(rbind, lapply(years, function(y) {
  v <- subset(volumes, period == y)
  members <- design("members", y)
  f <- m$period == y
  a <- subset(coverage, year == y)
  d <- subset(draws, year == y)
  s <- subset(scores, year == y)
  p <- subset(means, year == y)
  training <- subset(v, role == "train")
  stopifnot(nrow(a) == 1, nrow(training) == a$train, sum(v$role == "calibrate") == a$calibrate,
            sum(v$role == "test") == a$test, setequal(members$htid, training$htid),
            !anyDuplicated(members[c("rep","bib")]), all(table(members$rep) == a$cap),
            all(members$bib == training$bib[match(members$htid,training$htid)]),
            all(d$cap == a$cap), all(d$contributing <= a$cap),
            nrow(unique(d[c("cal_pages","cal_pos","test_pages","test_pos")])) == 1,
            all(s$test_pages == d$test_pages[1]), all(s$positive == d$test_pos[1]),
            length(unique(s$test_books)) == 1, all(s$test_books <= a$test),
            all(table(s$tag, s$draw) == 1), nrow(s) == 20,
            all(abs(tapply(s$ap, s$tag, mean)[p$tag] - p$ap) < 1e-10))
  out <- data.frame(year = y, anchor = a$anchor, frame_vols = sum(f),
    frame_keys_in_decade = length(unique(m$ht_bib_key[f])),
    selected_vols = nrow(v), selected_BK = sum(v$fmt == "BK"), selected_SE = sum(v$fmt == "SE"),
    train_union_vols = a$train, train_union_keys = length(unique(training$bib)),
    cal_selected = a$calibrate, test_selected = a$test,
    all_eligible_pages = a$eligible, all_eligible_hits = a$positive, all_emitted = a$emitted,
    draw_cap = a$cap, contributors_min = min(d$contributing), contributors_max = max(d$contributing),
    train_pages_min = min(d$train_pages), train_pages_max = max(d$train_pages),
    train_hits_min = min(d$train_pos), train_hits_max = max(d$train_pos),
    cal_pages = d$cal_pages[1], cal_hits = d$cal_pos[1], test_scored_vols = s$test_books[1],
    test_pages = s$test_pages[1], test_hits = s$positive[1], test_prevalence = s$positive[1]/s$test_pages[1])
  for (tag in c("elastic","svm","bayes","tree")) out[[paste0("ap_",tag)]] <- p$ap[p$tag == tag]
  out$ap_elastic <- longer$ap[longer$year == y]
  out
}))
print(colSums(ledger[c("frame_vols","selected_vols","selected_BK","selected_SE",
                      "train_union_vols","train_union_keys","cal_selected","test_selected",
                      "all_eligible_pages","all_eligible_hits","all_emitted",
                      "cal_pages","cal_hits","test_scored_vols","test_pages","test_hits")]))
print(subset(ledger, year %in% c(1700, 1830, 1940, 2010)))
print(summary(subset(draws, cap == 3000)[c("contributing","train_pages","train_pos")]))
means <- rbind(subset(means, tag != "elastic"), longer[names(means)])
for (d in list(means, subset(means, cap == 3000))) {
  print(aggregate(cbind(ap, f1, roc, loss) ~ tag, d, mean))
  print(table(vapply(split(d, d$year), function(x) x$tag[which.max(x$ap)], character(1))))
}
for (file in c("conditional","masked")) {
  x <- read_table(corrected, file)
  print(aggregate(cbind(ap,delta) ~ method, x, mean))
  print(aggregate(cbind(wins = delta > 0, above = lo > 0, below = hi < 0) ~ method, x, sum))
}
cases <- read_table(v4, "design")
parts <- read.delim("exports/v4-20261221/context.tsv", colClasses = "character")
pool <- subset(volumes, role == "train" & period %in% cases$year)
j <- match(parts$htid, pool$htid)
stopifnot(!anyDuplicated(parts$htid), setequal(pool$htid, parts$htid),
          all(parts$bib == pool$bib[j]), all(parts$year == pool$period[j]),
          !anyDuplicated(unique(parts[c("bib","role")])$bib), all(cases$split == 1))
print(table(parts$role))
print(table(unique(parts[c("bib","role")])$role))
# Each context partitions the same pages. Collapse the ten copies before summing.
counts <- unique(with(cases, data.frame(year, role, pages=A+B+C+D, hits=A+C)))
stopifnot(nrow(counts) == 18)
print(colSums(counts[c("pages","hits")]))
write.csv(ledger, "notes/decades.csv", row.names = FALSE)

# Only the archived 1830s lists are needed for this comparison of sampling frames.
root <- "exports/concept-worksets-20261220"
snapshot <- read.delim(file.path(root, "state/progress.tsv"))
print(table(snapshot$period))
frame <- subset(snapshot, period == 1830)
stopifnot(nrow(frame) == 13, !anyDuplicated(frame$term), "democracy" %in% frame$term)
ids <- setNames(lapply(frame$term, function(term) {
  path <- file.path(root, "lists", paste0(term,"-1830.tsv.gz"))
  f <- gzfile(path, "rt")
  on.exit(close(f))
  z <- read.delim(f, header = FALSE, colClasses = c("character","integer"))
  stopifnot(!anyDuplicated(z[[1]]), all(z[[2]] > 0))
  z[[1]]
}), frame$term)
stopifnot(all(lengths(ids) == frame$eligible),
          setequal(ids$democracy, m$htid[m$period == 1830]))
overlap <- data.frame(term=frame$term, raw_hits_vols=frame$raw, eligible_vols=lengths(ids),
                      also_democracy=vapply(ids, function(x) sum(x %in% ids$democracy), integer(1)))
overlap$only_outside_democracy <- overlap$eligible_vols - overlap$also_democracy
cat("Distinct eligible 1830s volumes", length(unique(unlist(ids, use.names = FALSE))), "\n")
write.csv(overlap, "notes/worksets-1830.csv", row.names = FALSE)
