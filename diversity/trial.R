# Cluster the 1860s pages by evidence and compare the four readers. See diversity/protocol.md.
# Run from the project root. Page-level results stay in exports/. Prints the aggregate results.
source("diversity/common.R")
options(width = 170)
year <- 1860
base <- "exports/diversity-20261222"
out <- "data/diversity_20261222"
dir.create(out, recursive = TRUE, showWarnings = FALSE)
emit <- function(x, name) write.csv(x, file.path(out, paste0(name, ".csv")), row.names = FALSE, fileEncoding = "UTF-8")
readers <- c("elastic", "svm", "bayes", "tree")
classical <- c("athens", "athenian", "athenians", "sparta", "spartan", "solon", "pericles", "greek", "greece")
party <- c("party", "parties", "convention", "candidate", "vote", "votes", "platform", "election", "congress", "president",
           "douglas")

p <- readRDS(file.path(base, sprintf("results/%s-pages.rds", year)))
fits <- lapply(list.files(file.path(base, "results"), sprintf("^%s-(tree|linear)-[1-5][.]rds$", year), full.names = TRUE), readRDS)
stopifnot(length(fits) == 10)
n <- nrow(p$pages)
train <- p$pages$role == "train"
parts <- lapply(setNames(readers, readers), function(k) {
  f <- Filter(function(z) k %in% names(z$readers), fits)
  f <- f[order(vapply(f, `[[`, 1, "draw"))]
  lapply(f, function(z) list(pages = z$pages, evidence = z$readers[[k]]$evidence, absent = z$readers[[k]]$absent))
})
metrics <- do.call(rbind, lapply(fits, function(z) do.call(rbind, lapply(z$readers, `[[`, "metrics"))))
emit(metrics, "performance")
print(aggregate(cbind(ap, roc) ~ reader, metrics, mean), digits = 3)

# Evidence per page, and pages with too little of it.
shares <- lapply(parts, function(q) evidence_shares(average_evidence(q, n)))
tfidf <- p$counts
df <- colSums(tfidf[train, ] > 0)
tfidf <- tfidf[, df >= 10]
tfidf@x <- 1 + log(tfidf@x)
topic <- evidence_shares(as(tfidf %*% Diagonal(x = log(sum(train) / df[df >= 10])), "CsparseMatrix") |>
                           (\(m) {colnames(m) <- colnames(tfidf); m})())
thin <- sapply(shares, function(s) s$words < 3 | s$total <= quantile(s$total[train], .05))
cat("\nTraining pages with too little evidence, by reader:\n")
print(colSums(thin[train, ]))
cat("Pages thin for this many readers:\n")
print(table(rowSums(thin[train, ])))
size <- rowSums(p$counts)
cat("Median words on the page, by number of readers finding it thin:\n")
print(tapply(size[train], rowSums(thin[train, ]), median))
spread <- data.frame(reader = readers, words = sapply(shares, function(s) median(s$words[train])),
                     effective = sapply(shares, function(s) {
                       q <- s$share[train, ]
                       q@x <- q@x * log(q@x)
                       median(exp(-rowSums(q)))
                     }))
cat("\nWords that contribute, and effective number, on a typical page:\n")
print(spread, row.names = FALSE, digits = 3)
emit(spread, "evidence_spread")

# One common set of pages, so every comparison uses the same ones.
use <- which(train & rowSums(thin) == 0)
record <- p$pages$bib[use]
score <- lapply(c(shares, list(topic = topic)), function(s) hellinger_pca(s$share[use, ]))
cat("\nPages clustered:", length(use), "from", length(unique(record)), "records. Variance kept by 30 components:\n")
print(sapply(c(shares, list(topic = topic)), function(s) attr(hellinger_pca(s$share[use, ]), "explained")), digits = 2)

# Agreement on distances, without clusters.
sets <- names(score)
agree <- sapply(sets, function(a) sapply(sets, function(b) distance_agreement(score[[a]], score[[b]], record)))
cat("\nRank correlation of distances between pages, evidence averaged over draws:\n")
print(agree, digits = 2)
emit(data.frame(set = rownames(agree), agree), "distance_agreement")

# The same with single draws, so a reader's agreement with itself is on equal terms.
single <- function(k, d) {
  q <- parts[[k]][[d]]
  s <- evidence_shares(average_evidence(list(q), n))
  list(pages = q$pages, share = s$share)
}
draws <- unlist(lapply(readers, function(k) lapply(1:3, function(d) single(k, d))), recursive = FALSE)
key <- expand.grid(draw = 1:3, reader = readers)
common <- Reduce(intersect, c(lapply(draws, `[[`, "pages"), list(use)))
both <- lapply(draws, function(s) hellinger_pca(s$share[common, ]))
tcommon <- hellinger_pca(topic$share[common, ])
pairs <- t(combn(nrow(key), 2))
pairs <- pairs[key$draw[pairs[, 1]] != key$draw[pairs[, 2]], ]
single_agree <- data.frame(a = key$reader[pairs[, 1]], b = key$reader[pairs[, 2]],
  rho = apply(pairs, 1, function(i) distance_agreement(both[[i[1]]], both[[i[2]]], p$pages$bib[common], 60000L)))
single_topic <- tapply(sapply(both, distance_agreement, b = tcommon, record = p$pages$bib[common], n = 60000L), key$reader, mean)
cat("\nSingle draws,", length(common), "pages left out of all three. Same reader or two readers, always different draws:\n")
single_table <- with(single_agree, tapply(rho, list(a, b), mean))
print(single_table, digits = 2)
cat("Single draws against topic:\n")
print(single_topic, digits = 2)
emit(rbind(aggregate(rho ~ a + b, single_agree, mean), data.frame(a = names(single_topic), b = "topic", rho = c(single_topic))),
     "single_draw_agreement")

# Groups for each reader and number of groups.
ks <- 3:12
fit <- lapply(score, function(s) lapply(setNames(ks, ks), function(k) groups_of(s, k)))
find <- function(s, group) {
  w <- leading_words(s$share[use, ], group)
  data.frame(classical = max(sapply(w, function(v) sum(v %in% classical))), party = max(sapply(w, function(v) sum(v %in% party))))
}
known <- do.call(rbind, lapply(sets, function(k) do.call(rbind, lapply(as.character(ks), function(j)
  data.frame(reader = k, k = as.integer(j), find(c(shares, list(topic = topic))[[k]], fit[[k]][[j]]$cluster))))))
cat("\nMost classical and party words among one group's top 15:\n")
print(reshape(known, idvar = "reader", timevar = "k", direction = "wide"), row.names = FALSE)
emit(known, "known_groups")

profiles <- do.call(rbind, lapply(sets, function(k) do.call(rbind, lapply(as.character(ks), function(j) {
  g <- fit[[k]][[j]]$cluster
  w <- leading_words(c(shares, list(topic = topic))[[k]]$share[use, ], g)
  data.frame(reader = k, k = as.integer(j), group = seq_along(w), pages = as.integer(table(g)),
             records = as.integer(tapply(record, g, function(v) length(unique(v)))), words = sapply(w, paste, collapse = " "))
}))))
emit(profiles, "groups")
for (k in sets) {
  cat("\n", k, "with 6 groups\n")
  print(profiles[profiles$reader == k & profiles$k == 6, c("pages", "records", "words")], row.names = FALSE, right = FALSE)
}

# Agreement between groupings.
cat("\nAdjusted Rand index between readers with 6 groups:\n")
rand <- sapply(sets, function(a) sapply(sets, function(b) ari(fit[[a]][["6"]]$cluster, fit[[b]][["6"]]$cluster)))
print(rand, digits = 2)
rand_all <- do.call(rbind, lapply(as.character(ks), function(j) do.call(rbind, combn(sets, 2, simplify = FALSE, FUN = function(v)
  data.frame(k = as.integer(j), a = v[1], b = v[2], ari = ari(fit[[v[1]]][[j]]$cluster, fit[[v[2]]][[j]]$cluster))))))
emit(rand_all, "group_agreement")
net <- lapply(score, network_groups)
cat("\nNetwork groups found, and their agreement with 6 k-means groups:\n")
print(rbind(groups = sapply(net, function(g) length(unique(g))),
            ari = mapply(function(g, f) ari(g, f[["6"]]$cluster), net, fit)), digits = 2)

# Tighter than data without groups, and stable when 20% of records are left out.
checks <- do.call(rbind, lapply(sets, function(s) {
  null <- lapply(1:5, function(i) no_groups(score[[s]], i))
  set.seed(20)
  keep <- replicate(6, record %in% sample(unique(record), floor(.8 * length(unique(record)))), simplify = FALSE)
  do.call(rbind, lapply(c(3, 4, 6, 8, 10, 12), function(k) {
    observed <- tightness(fit[[s]][[as.character(k)]])
    simulated <- sapply(null, function(m) tightness(groups_of(m, k, starts = 5)))
    g <- lapply(keep, function(i) nearest(score[[s]], groups_of(score[[s]][i, ], k, starts = 10)$centers))
    data.frame(reader = s, k, observed, null = mean(simulated), null_low = min(simulated),
               ari = median(combn(6, 2, function(v) ari(g[[v[1]]], g[[v[2]]]))))
  }))
}))
cat("\nTightness (lower is tighter) against data without groups, and stability:\n")
print(checks, row.names = FALSE, digits = 3)
emit(checks, "checks")

saveRDS(list(use = use, score = score, fit = lapply(fit, lapply, `[[`, "cluster"), network = net, thin = thin),
        file.path(base, "trial.rds"))
