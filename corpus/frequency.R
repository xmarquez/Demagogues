# Democracy over time from the corpus index, for the paper's two frequency figures. Run from the project root: Rscript corpus/frequency.R
# Needs the cluster (see corpus/README.md). Writes data/frequency_20261224. The note is notes/FREQUENCY_NOTE.md.

suppressPackageStartupMessages(source("corpus/search.R"))
out <- "data/frequency_20261224"
if (dir.exists(out)) stop(out, " exists already. Use a new dated folder.")
dir.create(out)

# Each set of volumes counted in full. The figures use the first
sets <- list(
  "books" = \() word_history("democracy"),
  "books, high date confidence" = \() word_history("democracy", min_date_confidence = "high"),
  "all English volumes" = \() word_history("democracy", serials = "include", part = "all")
)
index <- lapply(names(sets), \(n) mutate(sets[[n]](), series = n)) |> bind_rows() |>
  select(series, year, volumes, all_volumes, uses = occurrences, all_words)

# What the draft plots: Bookworm results saved by the pipeline, for every language
saved <- \(name) targets::tar_read_raw(name, store = here::here("_targets")) |> transmute(year = as.integer(as.character(date_year)), value)
bookworm <- saved("democracy_text_counts") |> rename(volumes = value) |>
  inner_join(rename(saved("total_texts"), all_volumes = value), by = "year") |>
  inner_join(rename(saved("democracy_word_counts"), uses = value), by = "year") |>
  inner_join(rename(saved("total_words"), all_words = value), by = "year") |>
  mutate(series = "Bookworm, all languages") |> filter(year <= 2019)

#' Eleven-year average centred on each year, weighted by the size of each year.
smooth <- function(count, total, year) vapply(year, \(y) sum(count[abs(year - y) <= 5]) / sum(total[abs(year - y) <= 5]), numeric(1))

frequency <- bind_rows(index, bookworm) |> arrange(series, year) |>
  mutate(percent = 100 * volumes / all_volumes, per_million = 1e6 * uses / all_words,
         percent_smooth = 100 * smooth(volumes, all_volumes, year), per_million_smooth = 1e6 * smooth(uses, all_words, year), .by = series)
readr::write_csv(mutate(frequency, across(where(is.double) & !c(volumes, all_volumes, uses, all_words), \(x) round(x, 3))), file.path(out, "frequency.csv"))

# Same periods and shading as the draft
wars <- tibble(xmin = c(1775, 1789, 1848, 1861, 1914, 1939, 1989), xmax = c(1787, 1810, 1849, 1865, 1918, 1945, 1991))

#' One of the draft's figures, redrawn.
#' @param y,label Column of `frequency`, and the axis title.
draw <- function(y, label) {
  keys <- c("English books (index)" = "books", "All languages (Bookworm, as in the draft)" = "Bookworm, all languages")
  d <- filter(frequency, series %in% keys, year <= 2009) |> mutate(series = factor(series, keys, names(keys)))
  ggplot(d, aes(year)) +
    geom_rect(data = wars, aes(xmin = xmin, xmax = xmax, ymin = -Inf, ymax = Inf), inherit.aes = FALSE, fill = "red", alpha = 0.12) +
    geom_line(data = filter(d, series == names(keys)[1]), aes(y = .data[[y]], colour = series), alpha = 0.3, linewidth = 0.4) +
    geom_line(aes(y = .data[[paste0(y, "_smooth")]], colour = series, linewidth = series)) +
    scale_colour_manual(values = c("#257de0", "#666666"), name = NULL) +
    scale_linewidth_manual(values = c(0.9, 0.6), name = NULL) +
    scale_x_continuous(breaks = seq(1700, 2000, 50), expand = expansion(0.01)) +
    scale_y_continuous(limits = c(0, NA), expand = expansion(c(0, 0.05))) +
    labs(x = "Approximate publication date", y = label) +
    theme_minimal(base_size = 12) +
    theme(legend.position = "top", legend.justification = "left", panel.grid.minor = element_blank(), panel.grid.major.x = element_blank())
}
ggsave(file.path(out, "percent_of_books.png"), draw("percent", "Books that use the word (%)"), width = 8, height = 4.5, dpi = 160, bg = "white")
ggsave(file.path(out, "per_million_words.png"), draw("per_million", "Uses per million words"), width = 8, height = 4.5, dpi = 160, bg = "white")
