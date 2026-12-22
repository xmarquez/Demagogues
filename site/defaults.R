# Colours and labels for the interactive charts. Edit here, then render the site.
#
# Discrete colours are what scale_colour_viridis_d() gives. `end = 0.8` stops short of the palest yellow, which is
# hard to see as a thin line on a white theme_bw() panel. Set `line_end <- 1` for the unmodified ggplot2 default.
line_end <- 0.8
discrete <- \(n) substr(viridisLite::viridis(n, end = line_end), 1, 7)

readers <- c(elastic = "Elastic net", svm = "Linear SVM", bayes = "Naïve Bayes", tree = "XGBoost")
nouns <- c(democracy = "Democracy", liberty = "Liberty", freedom = "Freedom")

# The word explorer has more words. Each group is compared within itself. `kind` completes "contained ... as". `family`
# describes the related words that the "Related words" control hides. The patterns must match the ones used for fitting, in
# families/words.R and authority/fit.R. `note` is the key of the sentence about them in index.qmd.
explorer <- c(nouns, authority = "Authority", authoritarian = "Authoritarian", authoritarianism = "Authoritarianism")
kinds <- ifelse(names(explorer) == "authoritarian", "an adjective or noun", "a noun")
hidden <- c(democracy = "^democra", liberty = "^(liberty$|liberties$|libertarian)",
            freedom = "^(free|frees|freed|freer|freest|freeing)$|^freedom", authority = "^authorit")
hidden <- c(hidden, authoritarian = hidden[["authority"]], authoritarianism = hidden[["authority"]])
notes <- paste0("family-", ifelse(grepl("^authorit", names(hidden)), "authority", names(hidden)))

defaults <- list(
  readers = list(names = as.list(readers), colours = setNames(as.list(discrete(4)), names(readers))),
  nouns = list(names = as.list(nouns), colours = setNames(as.list(discrete(3)), names(nouns))),
  words = list(
    names = as.list(explorer),
    kind = setNames(as.list(kinds), names(explorer)),
    groups = list(names(nouns), setdiff(names(explorer), names(nouns))),
    family = Map(\(pattern, note) list(pattern = pattern, note = note), as.list(hidden), notes)
  ),
  two = discrete(2),
  three = discrete(3),
  four = discrete(4),
  # Tiles, from low to high: scale_fill_viridis_c(option = "mako", direction = -1), without its near-white and near-black
  # ends. Try viridis(), rocket() or hcl.colors(101, "Blues 3", rev = TRUE) instead. If you change the direction, change
  # "Darker tiles" at the end of index.qmd.
  tiles = substr(viridisLite::mako(101, begin = 0.2, end = 0.95, direction = -1), 1, 7)
)
