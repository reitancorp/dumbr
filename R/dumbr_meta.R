#' Describe a data set without revealing its data
#'
#' `dumbr_meta()` builds a description of a data set — column names, types,
#' missingness, the shape of each column and the keys that link tables — that
#' you can hand to a colleague or a coding agent instead of the data itself.
#' No rows leave your environment, and the description is built to avoid
#' leaking individuals through the metadata:
#'
#' * numeric and date ranges are reported as rounded 5th–95th percentiles, never
#'   the exact minimum and maximum (the oldest patient is often one person);
#' * category levels are listed only when each has at least `k` observations;
#'   rarer levels are counted, not named;
#' * dates are coarsened to `date_unit`;
#' * identifier-like and free-text columns are described by their *pattern*
#'   (e.g. `"99999999-9999"`) or length, never by example values;
#' * shares and counts are rounded.
#'
#' Pass a named list of data frames to describe several tables at once; columns
#' that share a name across tables are reported as possible join keys, with the
#' share of values that match.
#'
#' Use [dumbr_from_meta()] to turn a description into a fully synthetic data set
#' that code can be run against, and `format()` or `print()` to get Markdown you
#' can paste into a prompt. Whether even aggregated metadata may leave a secure
#' environment depends on your data-use agreements; checking that is up to you.
#'
#' @param x A `data.frame`, tibble or `matrix`, a named list of them, or a path
#'   to a data file or directory (read with the same readers as [dumbr_file()]).
#' @param k Smallest number of observations a category level must have to be
#'   named. Defaults to 10.
#' @param max_levels Categorical columns with more distinct values than this
#'   are summarised rather than listed. Defaults to 30.
#' @param date_unit Granularity for dates: `"month"` (default), `"year"` or
#'   `"day"`.
#' @param digits Significant digits for numeric summaries. Defaults to 2.
#'
#' @return An object of class `dumbr_meta`: a list with one element per table,
#'   each holding `rows`, `columns` (a list of column descriptions) and `keys`,
#'   plus `joins` when several tables are given.
#'
#' @examples
#' df <- data.frame(
#'   id   = sprintf("P%04d", 1:200),
#'   age  = round(rnorm(200, 65, 10)),
#'   sex  = sample(c("F", "M"), 200, replace = TRUE),
#'   adm  = as.Date("2020-01-01") + sample(0:700, 200, replace = TRUE)
#' )
#' meta <- dumbr_meta(df)
#' meta
#' head(dumbr_from_meta(meta, n = 5, seed = 1))
#'
#' @export
dumbr_meta <- function(x, k = 10, max_levels = 30,
                       date_unit = c("month", "year", "day"), digits = 2) {
  date_unit <- match.arg(date_unit)
  tables <- .meta_tables(x)
  out <- lapply(tables, .meta_table, k = k, max_levels = max_levels,
                date_unit = date_unit, digits = digits)
  meta <- list(tables = out,
               joins = if (length(tables) > 1) .meta_joins(tables) else NULL,
               settings = list(k = k, max_levels = max_levels,
                               date_unit = date_unit, digits = digits))
  structure(meta, class = "dumbr_meta")
}

## Internal ---------------------------------------------------------------------

.meta_tables <- function(x) {
  if (is.character(x) && length(x) == 1) {
    if (dir.exists(x)) {
      files <- list.files(x, full.names = TRUE)
      files <- files[!dir.exists(files)]
      tabs <- lapply(files, function(f) .dumbr_read(f, .dumbr_ext(f)))
      names(tabs) <- sub("\\.[^.]+$", "", basename(files))
      return(lapply(tabs, as.data.frame))
    }
    if (!file.exists(x)) stop("File not found: ", x, call. = FALSE)
    tab <- list(as.data.frame(.dumbr_read(x, .dumbr_ext(x))))
    names(tab) <- sub("\\.[^.]+$", "", basename(x))
    return(tab)
  }
  if (is.data.frame(x) || is.matrix(x)) return(list(data = as.data.frame(x)))
  if (is.list(x) && length(x) && all(vapply(x, function(t) is.data.frame(t) || is.matrix(t), TRUE))) {
    if (is.null(names(x)) || any(names(x) == "")) names(x) <- paste0("table", seq_along(x))
    return(lapply(x, as.data.frame))
  }
  stop("`x` must be a data frame, a named list of data frames, or a path.", call. = FALSE)
}

.meta_round <- function(v, digits) signif(v, digits)

.meta_share <- function(n, total) if (total == 0) 0 else round(100 * n / total, 1)

.meta_kind <- function(v) {
  if (inherits(v, "POSIXt")) return("datetime")
  if (inherits(v, "Date")) return("date")
  if (is.factor(v)) return("factor")
  if (is.logical(v)) return("logical")
  if (is.numeric(v)) return(if (is.integer(v) || all(v == round(v), na.rm = TRUE)) "integer" else "numeric")
  if (is.character(v)) return("character")
  "other"
}

## The shape of a string with the values removed: digits -> 9, letters -> A / a.
.meta_pattern <- function(s) {
  s <- gsub("[0-9]", "9", s)
  s <- gsub("[A-ZÅÄÖ]", "A", s)
  gsub("[a-zåäö]", "a", s)
}

.meta_coarse_date <- function(d, unit) {
  d <- as.Date(d)
  switch(unit, day = format(d, "%Y-%m-%d"), month = format(d, "%Y-%m"), year = format(d, "%Y"))
}

.meta_column <- function(v, name, n, k, max_levels, date_unit, digits) {
  if (is.list(v)) v <- vapply(v, function(e) paste(format(e), collapse = ","), "")
  kind <- .meta_kind(v)
  miss <- sum(is.na(v))
  obs <- v[!is.na(v)]
  n_obs <- length(obs)
  n_unique <- length(unique(obs))
  col <- list(name = name, type = kind, class = class(v)[1],
              missing_pct = .meta_share(miss, n), n_unique = n_unique)
  lab <- attr(v, "label", exact = TRUE)
  if (!is.null(lab)) col$label <- as.character(lab)[1]
  if (n_obs == 0) return(c(col, list(note = "all missing")))

  key_like <- n_unique == n_obs && n_obs >= k

  if (kind %in% c("numeric", "integer")) {
    q <- stats::quantile(obs, c(0.05, 0.5, 0.95), names = FALSE, type = 7)
    col$p05 <- .meta_round(q[1], digits)
    col$median <- .meta_round(q[2], digits)
    col$p95 <- .meta_round(q[3], digits)
    col$negative <- any(obs < 0)
    if (key_like && kind == "integer") col$role <- "possible key (unique integers)"
  } else if (kind %in% c("date", "datetime")) {
    q <- stats::quantile(as.numeric(as.Date(obs)), c(0.05, 0.95), names = FALSE, type = 1)
    rng <- as.Date(q, origin = "1970-01-01")
    col$p05 <- .meta_coarse_date(rng[1], date_unit)
    col$p95 <- .meta_coarse_date(rng[2], date_unit)
    if (kind == "datetime") col$has_time <- any(format(obs, "%H:%M:%S") != "00:00:00")
  } else if (kind == "logical") {
    t <- sum(obs)
    col$true_pct <- if (t < k || n_obs - t < k) paste0("suppressed (< ", k, " in a group)") else .meta_share(t, n_obs)
  } else if (kind %in% c("factor", "character")) {
    s <- as.character(obs)
    nch <- nchar(s)
    if (kind == "factor") col$levels_declared <- length(levels(v))
    if (key_like || (kind == "character" && n_unique > 0.5 * n_obs && n_unique > max_levels)) {
      pats <- sort(table(.meta_pattern(s)), decreasing = TRUE)
      if (stats::median(nch) > 30 || length(pats) > 0.5 * n_obs) {
        col$role <- "free text"
        col$median_length <- .meta_round(stats::median(nch), digits)
      } else {
        col$role <- if (key_like) "possible key (unique values)" else "identifier-like"
        keep <- pats[pats >= k]
        col$patterns <- if (length(keep)) as.list(stats::setNames(.meta_share(as.numeric(keep), n_obs), names(keep))) else "too varied to show"
      }
    } else if (n_unique <= max_levels) {
      tab <- sort(table(s), decreasing = TRUE)
      shown <- tab[tab >= k]
      col$levels <- as.list(stats::setNames(.meta_share(as.numeric(shown), n_obs), names(shown)))
      rare <- tab[tab < k]
      if (length(rare)) col$rare_levels <- list(n_levels = length(rare), pct = .meta_share(sum(rare), n_obs))
    } else {
      tab <- sort(table(s), decreasing = TRUE)
      top <- utils::head(tab[tab >= k], 10)
      col$top_levels <- as.list(stats::setNames(.meta_share(as.numeric(top), n_obs), names(top)))
      col$note <- paste(n_unique, "distinct values; only the most common with at least", k, "observations are named")
    }
  }
  col
}

.meta_table <- function(df, k, max_levels, date_unit, digits) {
  n <- nrow(df)
  cols <- Map(.meta_column, df, names(df),
              MoreArgs = list(n = n, k = k, max_levels = max_levels,
                              date_unit = date_unit, digits = digits))
  keys <- names(df)[vapply(df, function(v) !anyNA(v) && !anyDuplicated(v) && n > 0, TRUE)]
  list(rows = n, columns = unname(cols), keys = keys)
}

.meta_joins <- function(tables) {
  nm <- names(tables)
  out <- list()
  for (i in seq_along(nm)) for (j in seq_along(nm)) if (i < j) {
    shared <- intersect(names(tables[[i]]), names(tables[[j]]))
    for (col in shared) {
      a <- unique(stats::na.omit(as.character(tables[[i]][[col]])))
      b <- unique(stats::na.omit(as.character(tables[[j]][[col]])))
      if (!length(a) || !length(b)) next
      m <- length(intersect(a, b))
      out[[length(out) + 1]] <- list(column = col, from = nm[i], to = nm[j],
                                     match_from_pct = .meta_share(m, length(a)),
                                     match_to_pct = .meta_share(m, length(b)))
    }
  }
  out
}

## Printing -------------------------------------------------------------------

.meta_describe <- function(c) {
  bits <- character()
  if (!is.null(c$role)) bits <- c(bits, c$role)
  if (!is.null(c$p05)) bits <- c(bits, paste0("p5–p95 ", c$p05, "–", c$p95,
                                             if (!is.null(c$median)) paste0(", median ", c$median) else ""))
  if (isTRUE(c$negative)) bits <- c(bits, "has negative values")
  if (isTRUE(c$has_time)) bits <- c(bits, "has time of day")
  if (!is.null(c$true_pct)) bits <- c(bits, paste0("TRUE ", c$true_pct, if (is.numeric(c$true_pct)) " %" else ""))
  lv <- c$levels %||% c$top_levels
  if (!is.null(lv)) bits <- c(bits, paste(paste0(names(lv), " (", unlist(lv), " %)"), collapse = ", "))
  if (!is.null(c$rare_levels)) bits <- c(bits, paste0(c$rare_levels$n_levels, " rare level(s) (", c$rare_levels$pct, " %)"))
  if (!is.null(c$patterns)) bits <- c(bits, if (is.list(c$patterns))
    paste("pattern", paste(paste0("`", names(c$patterns), "`"), collapse = ", ")) else c$patterns)
  if (!is.null(c$median_length)) bits <- c(bits, paste("median length", c$median_length))
  if (!is.null(c$note)) bits <- c(bits, c$note)
  paste(bits, collapse = "; ")
}

#' @export
format.dumbr_meta <- function(x, ...) {
  esc <- function(s) gsub("|", "\\|", s, fixed = TRUE)
  out <- c("# Data description (dumbr_meta)", "",
           paste0("No data values are included. Category levels with fewer than ", x$settings$k,
                  " observations are not named; ranges are 5th–95th percentiles; dates are by ",
                  x$settings$date_unit, "."))
  for (tn in names(x$tables)) {
    t <- x$tables[[tn]]
    out <- c(out, "", paste0("## ", tn), "",
             paste0(t$rows, " rows, ", length(t$columns), " columns.",
                    if (length(t$keys)) paste0(" Unique, complete columns (key candidates): ", paste(t$keys, collapse = ", "), ".") else ""),
             "", "| Column | Type | Missing % | Distinct | Description |", "|---|---|---|---|---|")
    for (c in t$columns) {
      out <- c(out, paste0("| ", esc(c$name), if (!is.null(c$label)) paste0(" (", esc(c$label), ")") else "",
                           " | ", c$type, " | ", c$missing_pct, " | ", c$n_unique, " | ", esc(.meta_describe(c)), " |"))
    }
  }
  if (length(x$joins)) {
    out <- c(out, "", "## Possible joins", "", "| Column | Tables | Values matched |", "|---|---|---|")
    for (j in x$joins) out <- c(out, paste0("| ", j$column, " | ", j$from, " → ", j$to, " | ",
                                            j$match_from_pct, " % of ", j$from, ", ", j$match_to_pct, " % of ", j$to, " |"))
  }
  out
}

#' @export
print.dumbr_meta <- function(x, ...) {
  cat(format(x), sep = "\n")
  invisible(x)
}

#' Write a data description to a file
#'
#' Writes a [dumbr_meta()] description as Markdown (for people and prompts) or
#' JSON (for programs; requires \pkg{jsonlite}), chosen from the file extension.
#'
#' @param meta A `dumbr_meta` object.
#' @param path Output path ending in `.md` or `.json`.
#' @return `path`, invisibly.
#' @export
dumbr_meta_write <- function(meta, path) {
  stopifnot(inherits(meta, "dumbr_meta"))
  ext <- .dumbr_ext(path)
  if (ext == "md") {
    writeLines(format(meta), path)
  } else if (ext == "json") {
    if (!requireNamespace("jsonlite", quietly = TRUE)) stop("Writing JSON needs the 'jsonlite' package.", call. = FALSE)
    writeLines(jsonlite::toJSON(unclass(meta), auto_unbox = TRUE, pretty = TRUE, null = "null"), path)
  } else stop("Use a .md or .json path.", call. = FALSE)
  invisible(path)
}

## Synthetic data from a description -----------------------------------------

#' Generate fully synthetic data from a data description
#'
#' Builds a data set that matches a [dumbr_meta()] description — column names,
#' types, missingness, ranges, levels and identifier patterns — without using a
#' single real value. Unlike [dumbr()], which reshuffles the original values,
#' nothing here comes from the real data, so it is suitable for running code
#' in an environment where the data may not go. Columns are generated
#' independently, so relationships between them are not reproduced; shared key
#' columns are drawn from a common pool so that joins between tables work.
#'
#' @param meta A `dumbr_meta` object.
#' @param n Rows per table. Defaults to 100.
#' @param seed Optional integer seed for reproducible output.
#' @param mark Stamp the result as dumb data, as in [dumbr()].
#' @return A data frame, or a named list of data frames when `meta` describes
#'   several tables.
#' @export
dumbr_from_meta <- function(meta, n = 100, seed = NULL, mark = TRUE) {
  stopifnot(inherits(meta, "dumbr_meta"))
  if (!is.null(seed)) set.seed(seed)
  join_cols <- unique(vapply(meta$joins, `[[`, "", "column"))
  pool <- list()
  out <- lapply(meta$tables, function(t) {
    cols <- lapply(t$columns, function(c) {
      if (c$name %in% join_cols) {
        if (is.null(pool[[c$name]])) pool[[c$name]] <<- .synth_column(c, n)
        v <- sample(pool[[c$name]], n, replace = !(c$name %in% t$keys))
      } else v <- .synth_column(c, n)
      v
    })
    df <- as.data.frame(stats::setNames(cols, vapply(t$columns, `[[`, "", "name")),
                        stringsAsFactors = FALSE, check.names = FALSE)
    .dumbr_mark(df, mark, is_matrix = FALSE)
  })
  if (length(out) == 1) out[[1]] else out
}

.synth_column <- function(c, n) {
  draw_missing <- function(v) {
    if (c$missing_pct > 0) v[stats::runif(n) < c$missing_pct / 100] <- NA
    v
  }
  if (identical(c$note, "all missing")) return(rep(NA, n))
  v <- switch(c$type,
    integer = ,
    numeric = {
      if (!is.null(c$role) && grepl("key", c$role)) sample.int(max(10L * n, 1000L), n)
      else {
        lo <- c$p05; hi <- c$p95
        x <- stats::runif(n, lo, hi)
        if (c$type == "integer") round(x) else signif(x, 4)
      }
    },
    date = ,
    datetime = {
      parse <- function(s) as.Date(if (nchar(s) == 4) paste0(s, "-01-01") else if (nchar(s) == 7) paste0(s, "-01") else s)
      lo <- parse(c$p05); hi <- parse(c$p95)
      d <- lo + sample.int(max(as.integer(hi - lo), 0L) + 1L, n, replace = TRUE) - 1L
      if (c$type == "datetime") as.POSIXct(d) else d
    },
    logical = {
      p <- if (is.numeric(c$true_pct)) c$true_pct / 100 else 0.5
      stats::runif(n) < p
    },
    factor = ,
    character = {
      if (!is.null(c$patterns) && is.list(c$patterns)) {
        pat <- sample(names(c$patterns), n, replace = TRUE, prob = unlist(c$patterns))
        vapply(pat, .synth_from_pattern, "", USE.NAMES = FALSE)
      } else if (!is.null(c$role) && grepl("key|identifier", c$role)) {
        sprintf("ID%06d", sample.int(999999L, n))
      } else if (identical(c$role, "free text")) {
        rep(paste0("text ", strrep("x", max(1, round(c$median_length %||% 10) - 5))), n)
      } else {
        lv <- c$levels %||% c$top_levels
        probs <- unlist(lv)
        nm <- names(lv)
        if (!is.null(c$rare_levels)) {
          nm <- c(nm, paste0("other_", seq_len(c$rare_levels$n_levels)))
          probs <- c(probs, rep(c$rare_levels$pct / c$rare_levels$n_levels, c$rare_levels$n_levels))
        }
        if (!length(nm)) { nm <- "level_1"; probs <- 1 }
        x <- sample(nm, n, replace = TRUE, prob = probs)
        if (c$type == "factor") factor(x) else x
      }
    },
    rep(NA, n))
  draw_missing(v)
}

.synth_from_pattern <- function(p) {
  ch <- strsplit(p, "")[[1]]
  ch[ch == "9"] <- sample(0:9, sum(ch == "9"), replace = TRUE)
  ch[ch == "A"] <- sample(LETTERS, sum(ch == "A"), replace = TRUE)
  ch[ch == "a"] <- sample(letters, sum(ch == "a"), replace = TRUE)
  paste(ch, collapse = "")
}
