# Colours and labels for the interactive charts. Edit here, then render the site.
#
# Discrete colours are what scale_colour_viridis_d() gives. `end = 0.8` stops short of the palest yellow, which is
# hard to see as a thin line on a white theme_bw() panel. Set `line_end <- 1` for the unmodified ggplot2 default.
line_end <- 0.8
discrete <- \(n) substr(viridisLite::viridis(n, end = line_end), 1, 7)

readers <- c(elastic = "Elastic net", svm = "Linear SVM", bayes = "Naïve Bayes", tree = "XGBoost")
nouns <- c(democracy = "Democracy", liberty = "Liberty", freedom = "Freedom")

defaults <- list(
  readers = list(names = as.list(readers), colours = setNames(as.list(discrete(4)), names(readers))),
  nouns = list(names = as.list(nouns), colours = setNames(as.list(discrete(3)), names(nouns))),
  two = discrete(2),
  three = discrete(3),
  four = discrete(4),
  # Tiles: scale_fill_viridis_c()
  tiles = substr(viridisLite::viridis(101), 1, 7)
)
