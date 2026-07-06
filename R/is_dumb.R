#' Is this dumb data?
#'
#' Check whether an object or a data file has been marked as dumb data by
#' [dumbr()] (see its `mark` argument). Useful as a guard before running an
#' analysis on what you believe is the real data:
#' `stopifnot(!is_dumb(data))`.
#'
#' Detection looks for the marker column (default `dumb`, all `TRUE`) in a
#' data frame / tibble, the `dumb` attribute on a matrix, or the marker column
#' in a file. It cannot detect dumb data created with `mark = FALSE`.
#'
#' @param x A `data.frame`, tibble, `matrix`, or a path to a data file (of a
#'   format supported by [dumbr_file()]).
#' @param mark Name of the marker column to look for. Defaults to `"dumb"`;
#'   match whatever you passed to [dumbr()]'s `mark` argument.
#'
#' @return A single `TRUE`/`FALSE`.
#'
#' @examples
#' d <- dumbr(data.frame(a = 1:5, b = 6:10), seed = 1)
#' is_dumb(d)                                   # TRUE
#' is_dumb(data.frame(a = 1:5))                 # FALSE
#' is_dumb(dumbr(data.frame(a = 1:5), mark = FALSE))  # FALSE (not marked)
#'
#' @export
is_dumb <- function(x, mark = "dumb") {
  if (is.matrix(x)) return(isTRUE(attr(x, "dumb")))
  if (is.data.frame(x)) return(.dumbr_col_is_mark(x, mark))
  if (is.character(x) && length(x) == 1L) {
    if (!file.exists(x)) stop("File not found: ", x, call. = FALSE)
    return(.dumbr_col_is_mark(.dumbr_read_head(x), mark))
  }
  stop("`x` must be a data.frame, tibble, matrix or a file path.", call. = FALSE)
}

#' Does `d` carry a marker column that is present and all TRUE?
#' @noRd
.dumbr_col_is_mark <- function(d, mark) {
  if (!mark %in% names(d)) return(FALSE)
  v <- d[[mark]]
  length(v) > 0L && !anyNA(v) && all(v %in% TRUE)
}

#' Read just enough of a file to inspect its columns.
#' @noRd
.dumbr_read_head <- function(path, n = 5L) {
  fmt <- .dumbr_ext(path)
  switch(fmt,
    csv = ,
    txt = utils::read.csv(path, nrows = n, check.names = FALSE,
                          stringsAsFactors = FALSE),
    tsv = ,
    tab = utils::read.delim(path, nrows = n, check.names = FALSE,
                            stringsAsFactors = FALSE),
    .dumbr_read(path, fmt)  # other formats: read in full
  )
}
