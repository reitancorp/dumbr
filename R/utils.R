## Internal helpers for dumbr -------------------------------------------------
## Not exported. Kept dependency-free (base R only) so the package stays robust
## across dplyr / tidyverse releases.

#' Set up the random number generator for a dumbr call
#'
#' Honours `seed` for reproducibility. When `secure = TRUE` we attempt to seed
#' base R's generator from the \pkg{random} package (true randomness sourced
#' from random.org) and fall back gracefully with an informative message if the
#' package is missing or offline.
#'
#' @return A function `sampler(n_total, n_draw, replace)` returning integer
#'   indices in `seq_len(n_total)`.
#' @noRd
.dumbr_sampler <- function(secure = FALSE, seed = NULL) {
  if (!is.null(seed)) {
    if (secure) {
      warning("`seed` is ignored when `secure = TRUE` (true randomness is not ",
              "reproducible).", call. = FALSE)
    } else {
      set.seed(seed)
    }
  }

  if (secure) {
    ok <- requireNamespace("random", quietly = TRUE)
    if (ok) {
      seeded <- tryCatch({
        s <- random::randomNumbers(n = 1, min = 1, max = 1e6, col = 1)[1, 1]
        set.seed(s)
        TRUE
      }, error = function(e) FALSE)
      if (!seeded) {
        message("dumbr: could not reach random.org for secure randomness; ",
                "falling back to base R's generator.")
      }
    } else {
      message("dumbr: `secure = TRUE` needs the 'random' package ",
              "(install.packages('random')); falling back to base R's generator.")
    }
  }

  function(n_total, n_draw, replace) {
    sample.int(n_total, size = n_draw, replace = replace)
  }
}

#' Stamp the output as dumb data so it can't be mistaken for the real thing.
#'
#' For data frames / tibbles this prepends a marker column (default `dumb`,
#' all `TRUE`); for matrices, which cannot hold a mixed-type column, it attaches
#' a `dumb` attribute instead.
#' @noRd
.dumbr_mark <- function(x, mark, is_matrix) {
  if (isFALSE(mark) || is.null(mark)) return(x)
  col <- if (isTRUE(mark)) "dumb" else as.character(mark)[1]

  if (is_matrix) {
    attr(x, "dumb") <- TRUE
    return(x)
  }
  if (col %in% names(x)) {
    stop("marker column '", col, "' already exists in the data; pass a ",
         "different name via `mark=` or turn it off with `mark = FALSE`.",
         call. = FALSE)
  }
  x[[col]] <- rep(TRUE, nrow(x))
  x[, c(col, setdiff(names(x), col)), drop = FALSE]
}

#' Is a column numeric-like (safe to jitter as a number)?
#' @noRd
.dumbr_is_numericish <- function(v) {
  is.numeric(v) || inherits(v, "Date") || inherits(v, "POSIXct")
}

#' Draw `n` synthetic values for one column.
#'
#' Numeric-like columns are resampled from the empirical distribution; with
#' `jitter = TRUE` a smoothed bootstrap adds Gaussian noise scaled to the data,
#' so exact original values are unlikely to survive. Categorical columns are
#' resampled preserving observed frequencies. Column class is preserved.
#' @noRd
.dumbr_synthesize <- function(v, n, jitter, sampler) {
  keep <- v[!is.na(v)]
  if (length(keep) == 0L) return(v[rep(NA_integer_, n)])

  if (.dumbr_is_numericish(v)) {
    num <- as.numeric(keep)
    idx <- sampler(length(num), n, replace = TRUE)
    out <- num[idx]
    if (jitter && length(unique(num)) > 1L) {
      bw <- stats::bw.nrd0(num)
      out <- out + stats::rnorm(n, mean = 0, sd = bw)
      out <- pmin(pmax(out, min(num)), max(num))  # keep within observed range
    }
    if (is.integer(v)) out <- as.integer(round(out))
    if (inherits(v, "Date")) out <- structure(round(out), class = "Date")
    if (inherits(v, "POSIXct"))
      out <- structure(out, class = class(v), tzone = attr(v, "tzone"))
    return(out)
  }

  # categorical / logical / character: frequency-preserving resample
  idx <- sampler(length(keep), n, replace = TRUE)
  keep[idx]
}
