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

#' Salted FNV-1a 32-bit hash of one string, returned as a double in [0, 2^32).
#'
#' Pure base R, so the package carries no hashing dependency. All arithmetic is
#' kept below 2^53 so it is exact and platform-stable. The caller mixes in the
#' salt via the string it passes.
#' @noRd
.dumbr_fnv32 <- function(s) {
  bytes <- as.integer(charToRaw(s))
  h <- 2166136261            # FNV-1a offset basis
  P <- 16777619              # FNV-1a prime
  for (b in bytes) {
    low <- h %% 256
    h <- h - low + bitwXor(as.integer(low), b)              # XOR the low byte
    hi <- h %/% 65536
    lo <- h %% 65536
    h <- ((hi * P %% 65536) * 65536 + lo * P) %% 4294967296 # (h * P) mod 2^32
  }
  h
}

#' Deterministic pseudonym mapping for one ID column.
#'
#' The same input value always maps to the same output (given `salt`), so
#' repeated IDs, cross-column keys and cross-file joins survive, while the value
#' itself carries no information. Numeric IDs become opaque integers; character
#' / factor / other IDs become random-looking hex codes. Missing values stay
#' missing. Uses the salted FNV-1a hash above (no dependency, no RNG — so it is
#' independent of `secure` and stable across files sharing the same `seed`).
#' @noRd
.dumbr_anon_id <- function(v, salt) {
  is_na <- is.na(v)
  key <- as.character(v)
  u <- unique(key[!is_na])

  pre <- paste0(as.character(salt), ":a:")
  h1 <- vapply(u, function(s) .dumbr_fnv32(paste0(pre, s)),
               numeric(1), USE.NAMES = FALSE)
  h2 <- vapply(u, function(s) .dumbr_fnv32(paste0(sub(":a:$", ":b:", pre), s)),
               numeric(1), USE.NAMES = FALSE)

  if (is.numeric(v)) {
    M <- 2147483647L                              # .Machine$integer.max
    codes_u <- 1 + ((h1 + h2 * 65599) %% M)       # opaque integer in [1, M]
    if (anyDuplicated(codes_u)) {
      warning("dumbr: two distinct IDs collided on the same numeric code; ",
              "use character IDs or a different `seed` for guaranteed ",
              "uniqueness at this scale.", call. = FALSE)
    }
    codes_u <- as.integer(codes_u)
    out <- rep(NA_integer_, length(key))
  } else {
    hx <- function(x) sprintf("%04x%04x", as.integer(x %/% 65536),
                              as.integer(x %% 65536))
    codes_u <- paste0(hx(h1), hx(h2))             # 16-char hex, ~collision-free
    out <- rep(NA_character_, length(key))
  }

  out[!is_na] <- codes_u[match(key[!is_na], u)]
  if (is.factor(v)) out <- factor(out)
  out
}

#' Is a column numeric-like (safe to jitter as a number)?
#' @noRd
.dumbr_is_numericish <- function(v) {
  is.numeric(v) || inherits(v, "Date") || inherits(v, "POSIXct")
}

#' Draw `n` synthetic values for one column.
#'
#' Values are drawn (with replacement) from `pool`, keeping the column's class.
#' The default `pool = v` is the column itself, so the observed frequencies and
#' missing-value rate are preserved (`method = "synthetic"`). Passing
#' `pool = unique(v)` instead draws uniformly from the distinct values, dropping
#' the distribution and keeping only the support (`method = "uniform"`). For
#' numeric / date columns, `jitter = TRUE` adds smoothed-bootstrap Gaussian
#' noise scaled to the data so exact original values are unlikely to survive.
#' @noRd
.dumbr_synthesize <- function(v, n, jitter, sampler, pool = v) {
  if (length(v) == 0L) return(v[integer(0)])

  idx <- sampler(length(pool), n, replace = TRUE)
  out <- pool[idx]  # preserves class; frequencies follow `pool`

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
