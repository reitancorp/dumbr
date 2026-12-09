#' Create a dumb data set from your own data
#'
#' `dumbr()` builds a de-identified ("dumb") copy of a data set. By default it
#' shuffles every column independently, which preserves each column's
#' distribution (so a summary / baseline table stays meaningful) while breaking
#' the relationships between columns (so a regression on the dumb data is not
#' meaningful). You can selectively keep relationships with `keep_together` and
#' `by`, or generate brand new values with `method = "synthetic"`.
#'
#' To guard against confusing dumb data with the real thing, the result is
#' stamped with a marker (see `mark`) by default.
#'
#' The classic caveat of shuffling is that it re-uses the *original* values, so
#' identifiers such as names or social security numbers still appear in the
#' output. Drop those columns with `sens_cols`, or use
#' `method = "synthetic", jitter = TRUE` for numeric columns to avoid exact
#' original values.
#'
#' @param x A data set: a `data.frame`, tibble or `matrix`.
#' @param n Number of rows in the result. Defaults to `nrow(x)`. If `n` is
#'   greater than the number of rows, values are sampled with replacement (see
#'   `replace`). Ignored when `by` is supplied (group sizes are preserved).
#' @param method How new values are generated:
#'   * `"shuffle"` (default) reorders the existing values, preserving each
#'     column's distribution exactly.
#'   * `"synthetic"` resamples each column's values with replacement, preserving
#'     the distribution (and missing-value rate) on average.
#'   * `"uniform"` draws uniformly from each column's *distinct* values, keeping
#'     only the set of possible values and discarding their frequencies (the
#'     strongest scramble). `NA` counts as a value when the column has any.
#' @param by Optional character vector of column names. When supplied, shuffling
#'   / synthesis happens *within* each group defined by these columns, and the
#'   `by` columns themselves are left intact. This preserves group-level
#'   structure (e.g. distributions per treatment arm) while still breaking
#'   individual row links.
#' @param keep_together Optional character vector of column names that should be
#'   shuffled together as a block, so the relationships *among them* survive.
#'   Applies to `method = "shuffle"` only.
#' @param keep_as_is Optional character vector of column names to copy through
#'   unchanged (original order), instead of shuffling or synthesising them — for
#'   a key or category you need intact. Applies to both methods. Note the values
#'   are kept verbatim, so do not use it for sensitive columns.
#' @param id_cols Optional character vector of identifier columns to
#'   *pseudonymise* rather than shuffle: each distinct value is replaced by a
#'   stable, information-free code (numeric IDs become opaque integers; other
#'   IDs become random-looking codes). The mapping is deterministic given
#'   `seed`, so the same value always yields the same code — across columns,
#'   across files, and across runs — which keeps joins and repeated-ID (panel)
#'   structure intact while removing the original values. Missing values stay
#'   missing. Unlike a value drawn by the scramble methods, a pseudonym is a
#'   replacement that does not reuse the original value, so it is better suited
#'   to direct identifiers than shuffling. The `seed` works as a key: keep it
#'   secret, since anyone with it can recompute codes for candidate values. To keep
#'   IDs consistent across a multi-file project, pass the same `seed` to each
#'   call (e.g. via [dumbr_dir()]).
#' @param sens_cols Optional character vector of column names to drop before
#'   processing (e.g. personal identifiers). Equivalent to selecting them out
#'   yourself first.
#' @param replace Sampling with replacement when reordering. `NULL` (default)
#'   chooses automatically: `TRUE` when `n > nrow(x)`, otherwise `FALSE`.
#' @param jitter For `method = "synthetic"` or `"uniform"`: add
#'   distribution-scaled noise to numeric (and date) columns so exact original
#'   values are unlikely to appear. Defaults to `FALSE`.
#' @param seed Optional integer seed for reproducible output.
#' @param secure If `TRUE`, seed base R's generator using true randomness from
#'   the \pkg{random} package (random.org). Falls back to base R with a message
#'   if the package is unavailable or offline. Defaults to `FALSE`.
#' @param mark Stamp the result so it is hard to confuse with real data.
#'   `TRUE` (default) prepends a marker column named `dumb` (all `TRUE`);
#'   a string uses that column name instead; `FALSE` adds no marker. Matrix
#'   inputs receive a `dumb` attribute rather than a column.
#'
#' @return A de-identified object of the same class as `x` (`data.frame`, tibble
#'   or `matrix`), marked as dumb data unless `mark = FALSE`.
#'
#' @examples
#' df <- data.frame(
#'   id    = 1:6,
#'   group = rep(c("a", "b"), each = 3),
#'   score = c(10, 12, 9, 20, 22, 19)
#' )
#'
#' # Independent shuffle (distributions kept, relationships broken)
#' dumbr(df, seed = 1)
#'
#' # Keep the id/score relationship, break everything else
#' dumbr(df, keep_together = c("id", "score"), seed = 1)
#'
#' # Shuffle within each group, keeping group structure
#' dumbr(df, by = "group", seed = 1)
#'
#' # Generate new numeric values instead of reusing originals
#' dumbr(df, method = "synthetic", jitter = TRUE, sens_cols = "id", seed = 1)
#'
#' # Pseudonymise the id: opaque but stable, so joins still work
#' dumbr(df, id_cols = "id", seed = 1)
#'
#' @export
dumbr <- function(x,
                  n = nrow(x),
                  method = c("shuffle", "synthetic", "uniform"),
                  by = NULL,
                  keep_together = NULL,
                  keep_as_is = NULL,
                  id_cols = NULL,
                  sens_cols = NULL,
                  replace = NULL,
                  jitter = FALSE,
                  seed = NULL,
                  secure = FALSE,
                  mark = TRUE) {

  method <- match.arg(method)

  is_matrix <- is.matrix(x)
  if (!is.data.frame(x) && !is_matrix) {
    stop("`x` must be a data.frame, tibble or matrix, not ",
         class(x)[1], ".", call. = FALSE)
  }
  in_class <- class(x)

  d <- as.data.frame(x, stringsAsFactors = FALSE, optional = TRUE)

  # --- drop sensitive columns ------------------------------------------------
  if (!is.null(sens_cols)) {
    missing_cols <- setdiff(sens_cols, names(d))
    if (length(missing_cols)) {
      stop("`sens_cols` column(s) not found: ",
           paste(missing_cols, collapse = ", "), call. = FALSE)
    }
    d <- d[, setdiff(names(d), sens_cols), drop = FALSE]
  }

  if (ncol(d) == 0L) stop("No columns left to process.", call. = FALSE)

  # --- validate keep_together / by ------------------------------------------
  if (!is.null(keep_together)) {
    bad <- setdiff(keep_together, names(d))
    if (length(bad)) {
      stop("`keep_together` column(s) not found: ",
           paste(bad, collapse = ", "), call. = FALSE)
    }
    if (method != "shuffle") {
      warning("`keep_together` is ignored for method = \"", method, "\".",
              call. = FALSE)
      keep_together <- NULL
    }
  }
  if (!is.null(by)) {
    bad <- setdiff(by, names(d))
    if (length(bad)) {
      stop("`by` column(s) not found: ", paste(bad, collapse = ", "),
           call. = FALSE)
    }
    keep_together <- setdiff(keep_together, by)
  }
  if (!is.null(keep_as_is)) {
    bad <- setdiff(keep_as_is, names(d))
    if (length(bad)) {
      stop("`keep_as_is` column(s) not found: ",
           paste(bad, collapse = ", "), call. = FALSE)
    }
    clash <- intersect(keep_as_is, keep_together)
    if (length(clash)) {
      stop("column(s) cannot be in both `keep_as_is` and `keep_together`: ",
           paste(clash, collapse = ", "), call. = FALSE)
    }
    keep_as_is <- setdiff(keep_as_is, by)  # `by` columns are already kept intact
  }
  if (!is.null(id_cols)) {
    bad <- setdiff(id_cols, names(d))
    if (length(bad)) {
      stop("`id_cols` column(s) not found: ",
           paste(bad, collapse = ", "), call. = FALSE)
    }
    clash <- intersect(id_cols, c(keep_together, keep_as_is, by))
    if (length(clash)) {
      stop("column(s) cannot be `id_cols` and another role at once: ",
           paste(clash, collapse = ", "), call. = FALSE)
    }
  }

  if (length(n) != 1L) stop("`n` must be a single number.", call. = FALSE)
  n <- as.integer(round(n))
  if (is.na(n) || n < 0L) stop("`n` must be a non-negative number.", call. = FALSE)

  N <- nrow(d)
  if (is.null(replace)) replace <- n > N
  if (n > N && !replace) {
    stop("`n` (", n, ") is greater than the number of rows (", N,
         "); set `replace = TRUE` to allow duplicates.", call. = FALSE)
  }

  sampler <- .dumbr_sampler(secure = secure, seed = seed)
  id_salt <- if (is.null(seed)) 0L else seed  # stable pseudonyms across files

  # --- grouped path ----------------------------------------------------------
  if (!is.null(by)) {
    if (n != N) {
      warning("`n` is ignored when `by` is supplied; group sizes are ",
              "preserved.", call. = FALSE)
    }
    value_cols <- setdiff(names(d), by)
    groups <- interaction(d[by], drop = TRUE, lex.order = TRUE)
    groups <- addNA(groups, ifany = TRUE)  # keep rows whose `by` value is NA
    split_rows <- split(seq_len(N), groups)

    pieces <- lapply(split_rows, function(rows) {
      sub <- d[rows, , drop = FALSE]
      gen <- .dumbr_generate(sub[value_cols], length(rows), method,
                             keep_together, keep_as_is, id_cols, id_salt,
                             jitter, sampler, replace = FALSE)
      cbind(sub[, by, drop = FALSE],
            as.data.frame(gen, stringsAsFactors = FALSE, check.names = FALSE))
    })
    out_df <- do.call(rbind, pieces)
    out_df <- out_df[, names(d), drop = FALSE]
    rownames(out_df) <- NULL

  } else {
    # --- ungrouped path ------------------------------------------------------
    gen <- .dumbr_generate(d, n, method, keep_together, keep_as_is, id_cols,
                           id_salt, jitter, sampler, replace)
    out_df <- as.data.frame(gen, stringsAsFactors = FALSE, check.names = FALSE)
  }

  out <- .dumbr_restore_class(out_df, in_class, is_matrix)
  .dumbr_mark(out, mark, is_matrix)
}

#' Generate the shuffled / synthetic columns for one block of rows.
#' @noRd
.dumbr_generate <- function(d, n, method, keep_together, keep_as_is, id_cols,
                            id_salt, jitter, sampler, replace) {
  N <- nrow(d)
  cols <- names(d)
  out <- stats::setNames(vector("list", length(cols)), cols)

  # columns carried in original order (recycled if n > N): copied verbatim
  # (keep_as_is) or pseudonymised in place (id_cols)
  keep_as_is <- intersect(cols, keep_as_is)
  id_cols <- intersect(cols, id_cols)
  carried <- c(keep_as_is, id_cols)
  if (length(carried)) {
    asis_idx <- if (n <= N) seq_len(n) else rep_len(seq_len(N), n)
    for (nm in keep_as_is) out[[nm]] <- d[[nm]][asis_idx]
    for (nm in id_cols)    out[[nm]] <- .dumbr_anon_id(d[[nm]][asis_idx], id_salt)
  }
  proc <- setdiff(cols, carried)

  if (method == "synthetic" || method == "uniform") {
    for (nm in proc) {
      pool <- if (method == "uniform") unique(d[[nm]]) else d[[nm]]
      out[[nm]] <- .dumbr_synthesize(d[[nm]], n, jitter, sampler, pool = pool)
    }
  } else {
    shared_idx <- if (length(keep_together)) sampler(N, n, replace) else NULL
    for (nm in proc) {
      idx <- if (nm %in% keep_together) shared_idx else sampler(N, n, replace)
      out[[nm]] <- d[[nm]][idx]
    }
  }
  out
}

#' Coerce the internal data.frame back to the class of the input.
#' @noRd
.dumbr_restore_class <- function(out_df, in_class, is_matrix) {
  if (is_matrix) return(as.matrix(out_df))
  if ("tbl_df" %in% in_class && requireNamespace("tibble", quietly = TRUE)) {
    return(tibble::as_tibble(out_df))
  }
  out_df
}
