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
#' Values are resampled from the column's empirical distribution (with
#' replacement), which preserves both the observed frequencies and the rate of
#' missing values, and keeps the column's class. For numeric / date columns,
#' `jitter = TRUE` adds a smoothed-bootstrap Gaussian noise scaled to the data
#' so exact original values are unlikely to survive.
#' @noRd
.dumbr_synthesize <- function(v, n, jitter, sampler) {
  if (length(v) == 0L) return(v[integer(0)])

  idx <- sampler(length(v), n, replace = TRUE)
  out <- v[idx]  # preserves class, observed frequencies and NA rate

  if (jitter && .dumbr_is_numericish(v)) {
    obs <- as.numeric(v[!is.na(v)])
    if (length(unique(obs)) > 1L) {
      num <- as.numeric(out) + stats::rnorm(n, mean = 0, sd = stats::bw.nrd0(obs))
      num <- pmin(pmax(num, min(obs)), max(obs))  # keep within observed range
      out <- if (is.integer(v)) as.integer(round(num))
             else if (inherits(v, "Date")) structure(round(num), class = "Date")
             else if (inherits(v, "POSIXct"))
               structure(num, class = class(v), tzone = attr(v, "tzone"))
             else num
    }
  }
  out
}
