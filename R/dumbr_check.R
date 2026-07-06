#' Check a dumb data set against the original
#'
#' Compares an original data set with its dumb counterpart and reports the two
#' things [dumbr()] promises — that the per-column distributions are *preserved*
#' and that the relationships between columns are *broken* — plus a privacy
#' sniff (how many real rows survived intact). It is a report, not a pass/fail
#' test: read the numbers and judge for yourself.
#'
#' Only the columns present in *both* data sets are compared, so dropped
#' `sens_cols` and the `dumb` marker column are ignored automatically.
#'
#' @param x The original data set: a `data.frame`, tibble, `matrix`, or a path
#'   to a data file (any format [dumbr_file()] supports).
#' @param dumb The dumb data set to compare against (same accepted types). If
#'   `NULL` (default), it is produced by calling `dumbr(x, ...)`.
#' @param ... Passed to [dumbr()] when `dumb` is `NULL`.
#'
#' @return An object of class `"dumbr_check"` (a list), returned invisibly, with
#'   elements `rows`, `columns`, `privacy`, `marginals` (a data frame) and
#'   `relationships`. It has a `print` method.
#'
#' @examples
#' df <- data.frame(
#'   age    = round(rnorm(200, 50, 10)),
#'   height = rnorm(200, 170, 8),
#'   arm    = sample(c("a", "b"), 200, replace = TRUE)
#' )
#' df$weight <- df$height * 0.5 + rnorm(200)  # correlated with height
#'
#' dumbr_check(df, seed = 1)                       # dumb it and check
#' dumbr_check(df, dumbr(df, seed = 1))            # check a specific dumb set
#'
#' @export
dumbr_check <- function(x, dumb = NULL, ...) {
  orig <- .dumbr_as_df(x)
  dumb <- if (is.null(dumb)) dumbr(orig, ...) else .dumbr_as_df(dumb)

  shared  <- intersect(names(orig), names(dumb))
  if (length(shared) == 0L) {
    stop("The two data sets share no columns to compare.", call. = FALSE)
  }
  dropped <- setdiff(names(orig), names(dumb))
  added   <- setdiff(names(dumb), names(orig))

  o <- orig[shared]
  d <- dumb[shared]

  # --- privacy: how many dumb rows exactly reconstruct a real row -----------
  okey <- do.call(paste, c(o, sep = "\r"))
  dkey <- do.call(paste, c(d, sep = "\r"))
  n_identical <- sum(dkey %in% okey)

  # --- marginals: is each column's distribution preserved? ------------------
  marg <- do.call(rbind, lapply(shared, function(nm)
    .dumbr_marginal(o[[nm]], d[[nm]], nm)))

  # --- relationships: numeric correlations before vs after ------------------
  rel <- .dumbr_relationships(o, d)

  structure(
    list(
      rows    = c(original = nrow(orig), dumb = nrow(dumb)),
      columns = list(shared = shared, dropped = dropped, marker = added),
      privacy = list(identical_rows = n_identical,
                     fraction = if (nrow(dumb)) n_identical / nrow(dumb) else NA_real_),
      marginals = marg,
      relationships = rel
    ),
    class = "dumbr_check"
  )
}

#' Coerce accepted inputs (object or file path) to a data.frame.
#' @noRd
.dumbr_as_df <- function(x) {
  if (is.character(x) && length(x) == 1L) {
    if (!file.exists(x)) stop("File not found: ", x, call. = FALSE)
    x <- .dumbr_read(x, .dumbr_ext(x))
  }
  if (!is.data.frame(x) && !is.matrix(x)) {
    stop("Inputs must be a data.frame, tibble, matrix or file path.", call. = FALSE)
  }
  as.data.frame(x, stringsAsFactors = FALSE, optional = TRUE)
}

#' Compare one column's distribution in original vs dumb.
#' @noRd
.dumbr_marginal <- function(ov, dv, nm) {
  same_multiset <- length(ov) == length(dv) &&
    isTRUE(all.equal(sort(as.character(ov), na.last = TRUE),
                     sort(as.character(dv), na.last = TRUE)))

  if (same_multiset) {
    return(data.frame(column = nm, status = "exact", detail = "",
                      stringsAsFactors = FALSE))
  }
  if (is.numeric(ov) || inherits(ov, "Date") || inherits(ov, "POSIXct")) {
    dmean <- mean(as.numeric(dv), na.rm = TRUE) - mean(as.numeric(ov), na.rm = TRUE)
    dsd   <- stats::sd(as.numeric(dv), na.rm = TRUE) - stats::sd(as.numeric(ov), na.rm = TRUE)
    detail <- sprintf("d(mean)=%+.3g, d(sd)=%+.3g", dmean, dsd)
  } else {
    po <- prop.table(table(ov, useNA = "ifany"))
    pd <- prop.table(table(dv, useNA = "ifany"))
    lv <- union(names(po), names(pd))
    drift <- max(abs(as.numeric(po[lv]) - as.numeric(pd[lv])), na.rm = TRUE)
    detail <- sprintf("max d(freq)=%.3g", drift)
  }
  data.frame(column = nm, status = "approx", detail = detail,
             stringsAsFactors = FALSE)
}

#' Summarise numeric correlations before and after.
#' @noRd
.dumbr_relationships <- function(o, d) {
  num <- names(o)[vapply(o, is.numeric, logical(1))]
  num <- num[num %in% names(d)[vapply(d, is.numeric, logical(1))]]
  if (length(num) < 2L) {
    return(list(n_numeric = length(num), max_before = NA_real_,
                max_after = NA_real_, top_pair = NA_character_))
  }
  co <- stats::cor(o[num], use = "pairwise.complete.obs")
  cd <- stats::cor(d[num], use = "pairwise.complete.obs")
  ut <- upper.tri(co)

  ao <- abs(co[ut]); ad <- abs(cd[ut])
  pairs <- outer(num, num, paste, sep = "~")[ut]
  top <- if (all(is.na(ad))) NA_character_
         else sprintf("%s (%.2f)", pairs[which.max(ad)], max(ad, na.rm = TRUE))

  list(n_numeric = length(num),
       max_before = max(ao, na.rm = TRUE),
       max_after  = max(ad, na.rm = TRUE),
       top_pair   = top)
}

#' @export
print.dumbr_check <- function(x, ...) {
  cat("-- dumbr check ------------------------------------------\n")
  cat(sprintf("Rows:    original %d  ->  dumb %d\n",
              x$rows[["original"]], x$rows[["dumb"]]))
  cat(sprintf("Columns: %d compared", length(x$columns$shared)))
  if (length(x$columns$dropped))
    cat(sprintf("  (dropped: %s)", paste(x$columns$dropped, collapse = ", ")))
  if (length(x$columns$marker))
    cat(sprintf("  (marker: %s)", paste(x$columns$marker, collapse = ", ")))
  cat("\n\n")

  cat("Privacy\n")
  cat(sprintf("  Real rows surviving intact: %d / %d (%.1f%%)\n",
              x$privacy$identical_rows, x$rows[["dumb"]],
              100 * x$privacy$fraction))
  cat("  note: shuffle reuses real values -- drop or synthesise identifiers\n\n")

  cat("Distributions preserved\n")
  m <- x$marginals
  n_exact <- sum(m$status == "exact")
  for (i in seq_len(nrow(m))) {
    cat(sprintf("  %-16s %-7s %s\n", m$column[i], m$status[i], m$detail[i]))
  }
  cat(sprintf("  -> %d/%d columns preserved exactly\n\n", n_exact, nrow(m)))

  cat("Relationships broken (numeric correlations)\n")
  r <- x$relationships
  if (r$n_numeric < 2L) {
    cat("  not enough numeric columns to assess (need >= 2)\n")
  } else {
    cat(sprintf("  max |correlation|:  original %.2f  ->  dumb %.2f\n",
                r$max_before, r$max_after))
    cat(sprintf("  strongest remaining pair:  %s\n", r$top_pair))
  }
  cat("---------------------------------------------------------\n")
  invisible(x)
}
