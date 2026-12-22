# The words hidden with each target, in lower case. The first three are those of v6 (v6/refit.R) and the Shared books page.
families <- c(democracy = "^democra.*$",
              liberty = "^(liberty|liberties|libertarian.*)$",
              freedom = "^(free|frees|freed|freer|freest|freeing|freedom.*)$")
#' Which columns of a count matrix belong to the target's word family?
#'
#' @param columns Names of the form word_tag.
#' @param target One of names(families).
#' @return Logical vector.
in_family <- function(columns, target) grepl(families[[target]], sub("_[^_]+$", "", columns))
