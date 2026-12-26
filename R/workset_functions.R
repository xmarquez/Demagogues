#' Build a HathiTrust workset with a Bookworm fallback
#'
#' Attempts the legacy HTRC Solr workset builder or, when requested, uses
#' HathiTrust+Bookworm search results to retrieve HTIDs by term and publication
#' period. The Bookworm path is useful when the retired Solr Proxy or Workset
#' Builder Solr endpoint is unavailable.
#'
#' @param token Character vector of search terms.
#' @param pub_date Numeric vector of publication years to search.
#' @param lang Language code. The Solr path passes this to
#'   `hathiTools::workset_builder()`. The Bookworm path is filtered downstream
#'   against the local Hathi catalog metadata.
#' @param volumes_only Logical passed to the Solr builder.
#' @param token_join Boolean join for multiple terms, either `"AND"` or `"OR"`.
#' @param max_vols Maximum number of HTIDs to return.
#' @param method Workset source: `"auto"` tries Solr and falls back to Bookworm,
#'   `"solr"` requires Solr, `"bookworm"` skips Solr, and `"snapshot"` requires a
#'   complete local export for one English term and decade. Set the
#'   `HTRC_WORKSET_ROOT` environment variable to its parent directory.
#' @param verbose Logical; if `TRUE`, emit progress messages.
#'
#' @return A workset with `htid` and source-specific fields such as matching
#'   page counts (`n`) for Solr or titles and URLs for Bookworm.
workset_builder_resilient <- function(token,
                                      pub_date,
                                      lang = "eng",
                                      volumes_only = TRUE,
                                      token_join = c("AND", "OR"),
                                      max_vols = Inf,
                                      method = c("auto", "solr", "bookworm", "snapshot"),
                                      verbose = FALSE) {
  method <- match.arg(method)
  token_join <- match.arg(token_join)

  if (method == "snapshot") {
    if (!isTRUE(volumes_only) || !lang %in% c("eng", "en") || !is.numeric(pub_date) ||
        length(pub_date) != 10L || anyNA(pub_date) || min(pub_date) %% 10 != 0 ||
        !setequal(pub_date, min(pub_date) + 0:9)) {
      stop("Snapshots cover English volume counts for one complete decade.")
    }
    return(read_ef_workset(token, min(pub_date), max_vols = max_vols))
  }

  if (method %in% c("auto", "solr")) {
    solr_result <- tryCatch(
      hathiTools::workset_builder(
        token = token,
        pub_date = pub_date,
        lang = lang,
        volumes_only = volumes_only,
        token_join = token_join,
        max_vols = max_vols,
        verbose = verbose
      ),
      error = function(e) e
    )

    if (!inherits(solr_result, "error")) {
      return(solr_result)
    }

    if (identical(method, "solr")) {
      stop(conditionMessage(solr_result), call. = FALSE)
    }

    warning(
      "Solr workset query failed; falling back to Bookworm search_results. ",
      conditionMessage(solr_result),
      call. = FALSE
    )
  }

  bookworm_workset_builder(
    token = token,
    pub_date = pub_date,
    token_join = token_join,
    max_vols = max_vols,
    verbose = verbose
  )
}

#' Read a verified term-by-decade export without a network fallback
#'
#' @param term Single lowercase search term.
#' @param period First year of a decade from 1700 through 2010.
#' @param root Run directory containing raw/ and lists/ subdirectories.
#' @param eligible If TRUE use the English, catalogue-filtered membership.
#'   A membership list alone does not certify EF file availability.
#' @param max_vols Maximum records after sorting on matching page count.
#' @return A hathi_workset tibble with htid and n, descending by n. Empty
#'   exports are valid for rare terms. Incomplete exports are never read.
read_ef_workset <- function(term, period, root = Sys.getenv("HTRC_WORKSET_ROOT"),
                            eligible = FALSE, max_vols = Inf) {
  stopifnot(length(term) == 1L, !is.na(term), grepl("^[a-z]+$", term),
            length(period) == 1L, period %in% seq(1700, 2010, 10),
            length(max_vols) == 1L, is.numeric(max_vols), max_vols >= 0)
  if (!nzchar(root)) stop("Specify root or set HTRC_WORKSET_ROOT.")
  path <- file.path(root, if (eligible) "lists" else "raw",
                    sprintf("%s-%d.tsv.gz", term, as.integer(period)))
  if (!file.exists(path)) stop("Workset export unavailable: ", path)
  con <- gzfile(path, "rt", encoding = "UTF-8")
  on.exit(close(con))
  rows <- withCallingHandlers(readLines(con), warning = function(w) stop(conditionMessage(w)))
  if (length(rows)) {
    if (any(!grepl("^[^\t]+\t[1-9][0-9]*$", rows))) stop("Malformed workset: ", path)
    x <- tibble::tibble(htid = sub("\t.*$", "", rows),
                        n = as.integer(sub("^.*\t", "", rows)))
    if (anyNA(x$n) || anyDuplicated(x$htid)) stop("Invalid workset: ", path)
    x <- x[order(-x$n, x$htid, method = "radix"), ]
  } else {
    x <- tibble::tibble(htid = character(), n = integer())
  }
  if (is.finite(max_vols)) x <- utils::head(x, as.integer(max_vols))
  attr(x, "query") <- term
  attr(x, "source") <- path
  class(x) <- c("hathi_workset", class(x))
  x
}

#' Build a workset from HathiTrust+Bookworm search results
#'
#' Queries Bookworm once per term for the supplied publication-year range, then
#' unions or intersects the HTIDs according to `token_join`. Stops if any query
#' fails, so that a service fault can't pass for a word that no book contains.
#'
#' @param token Character vector of terms to search.
#' @param pub_date Numeric vector of publication years.
#' @param token_join Boolean join for multiple terms, either `"AND"` or `"OR"`.
#' @param max_vols Maximum number of HTIDs to return.
#' @param verbose Logical; if `TRUE`, emit progress messages.
#'
#' @return A `hathi_workset` tibble.
#' @keywords internal
bookworm_workset_builder <- function(token,
                                     pub_date,
                                     token_join = c("AND", "OR"),
                                     max_vols = Inf,
                                     verbose = FALSE) {
  token_join <- match.arg(token_join)
  token <- unique(as.character(token))
  lims <- range(pub_date, na.rm = TRUE)

  if (verbose) {
    message(
      "Bookworm workset query: ",
      paste(token, collapse = paste0(" ", token_join, " ")),
      " (", lims[1], "-", lims[2], ")"
    )
  }

  results <- purrr::map(token, function(term) {
    tryCatch(
      hathiTools::query_bookworm(
        term,
        method = "search_results",
        lims = lims,
        ignore_case = TRUE
      ),
      error = function(e) {
        # Never return an empty workset here: it would replace a stored one.
        stop(
          "Bookworm query failed for term `", term, "` (", lims[1], "-", lims[2], "): ",
          conditionMessage(e),
          call. = FALSE
        )
      }
    )
  })

  if (identical(token_join, "AND") && length(results) > 1) {
    keep_ids <- purrr::map(results, "htid") |>
      purrr::reduce(intersect)
    out <- dplyr::bind_rows(results) |>
      dplyr::filter(htid %in% keep_ids)
  } else {
    out <- dplyr::bind_rows(results)
  }

  out <- out |>
    dplyr::filter(!is.na(htid), htid != "") |>
    dplyr::distinct(htid, .keep_all = TRUE)

  if (!is.infinite(max_vols)) {
    out <- dplyr::slice_head(out, n = max_vols)
  }

  attr(out, "query") <- paste(token, collapse = paste0(" ", token_join, " "))
  attr(out, "source") <- "bookworm_search_results"
  class(out) <- c("hathi_workset", class(out))
  out
}
