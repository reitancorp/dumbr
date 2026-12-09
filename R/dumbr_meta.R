#' Describe a data set without including its data values
#'
#' `dumbr_meta()` builds a description of a data set — column names, types,
#' missingness, the shape of each column and the keys that link tables — that
#' you can hand to a colleague or a coding agent instead of the data itself.
#' No rows leave your environment, and the description is built to reduce
#' the risk of revealing individuals through the metadata:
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
#' Identifier columns also get their *structure*: whether they are consecutive
#' integers, and how many rows each value typically has (e.g. admissions per
#' person). Pass a named list of data frames, or a directory, to describe
#' several tables at once; columns that share a name across tables are reported
#' as possible join keys, with the share of values that match.
#'
#' Large files do not need to fit in memory: with `engine = "duckdb"` (the
#' default for Parquet and CSV paths when \pkg{duckdb} is installed) every
#' statistic is computed by DuckDB directly on the files.
#'
#' Use [dumbr_from_meta()] to turn a description into a fully synthetic data set
#' that code can be run against, and `format()` or `print()` to get Markdown you
#' can paste into a prompt. How much protection this gives depends on your data (size, rare values and
#' combinations, what it could be linked with). It is up to you to judge whether
#' it is sufficient, and whether even aggregated metadata may leave a secure
#' environment under your data-use agreements.
#'
#' @param x A `data.frame`, tibble or `matrix`, a named list of them, or a path
#'   to a data file or a directory of data files.
#' @param k Smallest number of observations a category level must have to be
#'   named. Defaults to 10.
#' @param max_levels Categorical columns with more distinct values than this
#'   are summarised rather than listed. Defaults to 30.
#' @param date_unit Granularity for dates: `"month"` (default), `"year"` or
#'   `"day"`.
#' @param digits Significant digits for numeric summaries. Defaults to 2.
#' @param engine `"auto"` (default) uses DuckDB for Parquet and CSV paths when
#'   \pkg{duckdb} is installed, and reads into memory otherwise; `"memory"` or
#'   `"duckdb"` forces one.
#'
#' @return An object of class `dumbr_meta`: a list with `tables` (one element
#'   per table, holding `rows`, `columns` and `keys`), `joins` and `settings`.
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
                       date_unit = c("month", "year", "day"), digits = 2,
                       engine = c("auto", "memory", "duckdb")) {
  date_unit <- match.arg(date_unit)
  engine <- match.arg(engine)
  set <- list(k = k, max_levels = max_levels, date_unit = date_unit, digits = digits)

  files <- if (is.character(x) && length(x) == 1) .meta_files(x) else NULL
  use_duckdb <- !is.null(files) && (engine == "duckdb" ||
    (engine == "auto" && all(.dumbr_ext(files) %in% c("parquet", "pq", "csv", "tsv")) &&
       requireNamespace("duckdb", quietly = TRUE)))

  if (use_duckdb) {
    res <- .meta_duckdb(files, set)
  } else {
    tables <- if (is.null(files)) .meta_tables(x) else .meta_read(files)
    stats <- lapply(tables, function(df) lapply(names(df), function(nm) .stats_memory(df[[nm]], nm, max_levels)))
    res <- list(stats = stats,
                rows = vapply(tables, nrow, 1),
                joins = if (length(tables) > 1) .joins_memory(tables) else list())
  }

  out <- Map(function(st, rows) {
    cols <- lapply(st, .meta_describe_stats, set = set)
    keys <- vapply(st, function(s) s$miss == 0 && s$n_unique == rows && rows > 0, TRUE)
    list(rows = rows, columns = cols, keys = vapply(st, `[[`, "", "name")[keys])
  }, res$stats, res$rows)
  out <- .meta_mark_join_ids(out, res$stats, res$joins, digits)
  structure(list(tables = out, joins = res$joins, settings = set), class = "dumbr_meta")
}

## Inputs ---------------------------------------------------------------------

.meta_files <- function(x) {
  if (dir.exists(x)) {
    files <- list.files(x, full.names = TRUE)
    files <- files[!dir.exists(files)]
    if (!length(files)) stop("No files in ", x, call. = FALSE)
    return(files)
  }
  if (!file.exists(x)) stop("File not found: ", x, call. = FALSE)
  x
}

.meta_table_name <- function(f) sub("\\.[^.]+$", "", basename(f))

.meta_read <- function(files) {
  tabs <- lapply(files, function(f) as.data.frame(.dumbr_read(f, .dumbr_ext(f))))
  stats::setNames(tabs, .meta_table_name(files))
}

.meta_tables <- function(x) {
  if (is.data.frame(x) || is.matrix(x)) return(list(data = as.data.frame(x)))
  if (is.list(x) && length(x) && all(vapply(x, function(t) is.data.frame(t) || is.matrix(t), TRUE))) {
    if (is.null(names(x)) || any(names(x) == "")) names(x) <- paste0("table", seq_along(x))
    return(lapply(x, as.data.frame))
  }
  stop("`x` must be a data frame, a named list of data frames, or a path.", call. = FALSE)
}

## Column statistics ----------------------------------------------------------
## Both engines produce the same raw statistics per column; .meta_describe_stats()
## then applies the disclosure rules. Raw statistics never leave the package
## except through that function.

## The shape of a string with the values removed: digits -> 9, letters -> A / a.
.meta_pattern <- function(s) {
  s <- gsub("[0-9]", "9", s)
  s <- gsub("[A-ZÅÄÖ]", "A", s)
  gsub("[a-zåäö]", "a", s)
}

.meta_kind <- function(v) {
  if (inherits(v, "POSIXt")) return("datetime")
  if (inherits(v, "Date")) return("date")
  if (is.factor(v)) return("factor")
  if (is.logical(v)) return("logical")
  if (is.numeric(v)) return(if (is.integer(v) || all(v == round(v), na.rm = TRUE)) "integer" else "numeric")
  if (is.character(v)) return("character")
  "other"
}

.counts <- function(s) { t <- table(s); stats::setNames(as.numeric(t), names(t)) }

.stats_memory <- function(v, name, max_levels) {
  if (is.list(v)) v <- vapply(v, function(e) paste(format(e), collapse = ","), "")
  kind <- .meta_kind(v)
  obs <- v[!is.na(v)]
  st <- list(name = name, kind = kind, class = class(v)[1], n = length(v),
             miss = sum(is.na(v)), n_unique = length(unique(obs)))
  lab <- attr(v, "label", exact = TRUE)
  if (!is.null(lab)) st$label <- as.character(lab)[1]
  if (kind == "factor") st$levels_declared <- length(levels(v))
  n_obs <- length(obs)
  if (!n_obs) return(st)
  if (kind %in% c("numeric", "integer")) {
    st$q <- stats::quantile(obs, c(0.05, 0.5, 0.95), names = FALSE)
    st$negative <- any(obs < 0)
    if (kind == "integer" && st$n_unique == n_obs) st$sequential <- (max(obs) - min(obs) + 1) == n_obs
  } else if (kind %in% c("date", "datetime")) {
    st$q <- stats::quantile(as.numeric(as.Date(obs)), c(0.05, 0.95), names = FALSE, type = 1)
    if (kind == "datetime") st$has_time <- any(format(obs, "%H:%M:%S") != "00:00:00")
  } else if (kind == "logical") {
    st$true_n <- sum(obs)
  } else if (kind %in% c("factor", "character")) {
    s <- as.character(obs)
    cnt <- .counts(s)
    if (st$n_unique <= max_levels) st$values <- cnt
    else st$top <- utils::head(sort(cnt, decreasing = TRUE), 10)
    pats <- .counts(.meta_pattern(s))
    st$n_patterns <- length(pats)
    st$patterns <- utils::head(sort(pats, decreasing = TRUE), 20)
    st$median_nchar <- stats::median(nchar(s))
  }
  if (st$n_unique < n_obs && st$n_unique > max_levels) {
    st$rpv <- stats::quantile(as.numeric(table(obs)), c(0.5, 0.95), names = FALSE)
  }
  st
}

.joins_memory <- function(tables) {
  nm <- names(tables)
  out <- list()
  for (i in seq_along(nm)) for (j in seq_along(nm)) if (i < j) {
    for (col in intersect(names(tables[[i]]), names(tables[[j]]))) {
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

## DuckDB engine: every statistic is computed in SQL on the files; only
## aggregates are brought into R.

.duck_kind <- function(type) {
  t <- toupper(type)
  if (grepl("^(TINYINT|SMALLINT|INTEGER|BIGINT|HUGEINT|UTINYINT|USMALLINT|UINTEGER|UBIGINT)$", t)) return("integer")
  if (grepl("^(DOUBLE|FLOAT|REAL|DECIMAL)", t)) return("numeric")
  if (t == "DATE") return("date")
  if (grepl("^TIMESTAMP", t)) return("datetime")
  if (t == "BOOLEAN") return("logical")
  if (t == "VARCHAR") return("character")
  "other"
}

.duck_source <- function(f) {
  p <- gsub("'", "''", normalizePath(f))
  switch(.dumbr_ext(f), parquet = , pq = sprintf("read_parquet('%s')", p),
         tsv = sprintf("read_csv('%s', delim = '\\t')", p), sprintf("read_csv('%s')", p))
}

.meta_duckdb <- function(files, set) {
  if (!requireNamespace("duckdb", quietly = TRUE)) stop("engine = \"duckdb\" needs the 'duckdb' package.", call. = FALSE)
  con <- DBI::dbConnect(duckdb::duckdb())
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  q <- function(sql) DBI::dbGetQuery(con, sql)
  qi <- function(x) paste0('"', gsub('"', '""', x), '"')
  pat_sql <- function(c) sprintf("regexp_replace(regexp_replace(regexp_replace(%s, '[0-9]', '9', 'g'), '[A-ZÅÄÖ]', 'A', 'g'), '[a-zåäö]', 'a', 'g')", c)
  named <- function(d) stats::setNames(as.numeric(d$n), as.character(d$v))

  srcs <- stats::setNames(vapply(files, .duck_source, ""), .meta_table_name(files))
  stats <- list(); rows <- c(); cols_by_table <- list()
  for (tn in names(srcs)) {
    src <- srcs[[tn]]
    desc <- q(sprintf("DESCRIBE SELECT * FROM %s", src))
    rows[tn] <- q(sprintf("SELECT count(*) AS n FROM %s", src))$n
    cols_by_table[[tn]] <- desc$column_name
    stats[[tn]] <- lapply(seq_len(nrow(desc)), function(i) {
      nm <- desc$column_name[i]; c <- qi(nm); kind <- .duck_kind(desc$column_type[i])
      b <- q(sprintf("SELECT count(*) AS n, count(%s) AS nn, count(DISTINCT %s) AS nu FROM %s", c, c, src))
      st <- list(name = nm, kind = kind, class = desc$column_type[i], n = b$n, miss = b$n - b$nn, n_unique = b$nu)
      if (b$nn == 0) return(st)
      if (kind %in% c("integer", "numeric")) {
        r <- q(sprintf("SELECT quantile_cont(%s, 0.05) AS a, quantile_cont(%s, 0.5) AS m, quantile_cont(%s, 0.95) AS b,
                               min(%s) < 0 AS neg, max(%s) - min(%s) + 1 AS span, bool_and(%s = round(%s)) AS whole FROM %s",
                       c, c, c, c, c, c, c, c, src))
        if (kind == "numeric" && isTRUE(r$whole)) { kind <- "integer"; st$kind <- kind }
        st$q <- c(r$a, r$m, r$b); st$negative <- isTRUE(r$neg)
        if (kind == "integer" && b$nu == b$nn) st$sequential <- isTRUE(as.numeric(r$span) == b$nn)
      } else if (kind %in% c("date", "datetime")) {
        r <- q(sprintf("SELECT CAST(quantile_disc(CAST(%s AS DATE), 0.05) AS VARCHAR) AS a,
                               CAST(quantile_disc(CAST(%s AS DATE), 0.95) AS VARCHAR) AS b FROM %s", c, c, src))
        st$q <- as.numeric(as.Date(c(r$a, r$b)))
        if (kind == "datetime") st$has_time <- isTRUE(q(sprintf("SELECT bool_or(strftime(%s, '%%H:%%M:%%S') <> '00:00:00') AS t FROM %s", c, src))$t)
      } else if (kind == "logical") {
        st$true_n <- q(sprintf("SELECT sum(CAST(%s AS INTEGER)) AS t FROM %s", c, src))$t
      } else if (kind == "character") {
        if (b$nu <= set$max_levels) st$values <- named(q(sprintf("SELECT %s AS v, count(*) AS n FROM %s WHERE %s IS NOT NULL GROUP BY 1", c, src, c)))
        else st$top <- named(q(sprintf("SELECT %s AS v, count(*) AS n FROM %s WHERE %s IS NOT NULL GROUP BY 1 ORDER BY 2 DESC LIMIT 10", c, src, c)))
        p <- q(sprintf("SELECT %s AS v, count(*) AS n FROM %s WHERE %s IS NOT NULL GROUP BY 1 ORDER BY 2 DESC", pat_sql(c), src, c))
        st$n_patterns <- nrow(p); st$patterns <- named(utils::head(p, 20))
        st$median_nchar <- q(sprintf("SELECT median(length(%s)) AS m FROM %s", c, src))$m
      }
      if (b$nu < b$nn && b$nu > set$max_levels) {
        r <- q(sprintf("SELECT quantile_cont(n, 0.5) AS a, quantile_cont(n, 0.95) AS b FROM
                         (SELECT count(*) AS n FROM %s WHERE %s IS NOT NULL GROUP BY %s)", src, c, c))
        st$rpv <- c(r$a, r$b)
      }
      st
    })
  }
  joins <- list(); tn <- names(srcs)
  for (i in seq_along(tn)) for (j in seq_along(tn)) if (i < j) {
    for (col in intersect(cols_by_table[[tn[i]]], cols_by_table[[tn[j]]])) {
      c <- qi(col)
      r <- q(sprintf("WITH a AS (SELECT DISTINCT CAST(%s AS VARCHAR) AS v FROM %s WHERE %s IS NOT NULL),
                           b AS (SELECT DISTINCT CAST(%s AS VARCHAR) AS v FROM %s WHERE %s IS NOT NULL)
                      SELECT (SELECT count(*) FROM a) AS na, (SELECT count(*) FROM b) AS nb,
                             (SELECT count(*) FROM a JOIN b USING (v)) AS m",
                     c, srcs[[tn[i]]], c, c, srcs[[tn[j]]], c))
      if (r$na == 0 || r$nb == 0) next
      joins[[length(joins) + 1]] <- list(column = col, from = tn[i], to = tn[j],
                                         match_from_pct = .meta_share(r$m, r$na),
                                         match_to_pct = .meta_share(r$m, r$nb))
    }
  }
  list(stats = stats, rows = rows, joins = joins)
}

## Disclosure rules -----------------------------------------------------------

.meta_round <- function(v, digits) signif(v, digits)

.meta_share <- function(n, total) if (total == 0) 0 else round(100 * n / total, 1)

.meta_coarse_date <- function(d, unit) {
  d <- as.Date(d, origin = "1970-01-01")
  switch(unit, day = format(d, "%Y-%m-%d"), month = format(d, "%Y-%m"), year = format(d, "%Y"))
}

.meta_describe_stats <- function(st, set) {
  k <- set$k; digits <- set$digits
  kind <- if (st$kind == "factor") "factor" else st$kind
  col <- list(name = st$name, type = kind, class = st$class,
              missing_pct = .meta_share(st$miss, st$n), n_unique = st$n_unique)
  if (!is.null(st$label)) col$label <- st$label
  if (!is.null(st$levels_declared)) col$levels_declared <- st$levels_declared
  n_obs <- st$n - st$miss
  if (n_obs == 0) return(c(col, list(note = "all missing")))
  key_like <- st$n_unique == n_obs && n_obs >= k

  if (kind %in% c("numeric", "integer")) {
    col$p05 <- .meta_round(st$q[1], digits)
    col$median <- .meta_round(st$q[2], digits)
    col$p95 <- .meta_round(st$q[3], digits)
    col$negative <- isTRUE(st$negative)
    if (key_like && kind == "integer") {
      col$role <- "possible key (unique integers)"
      col$sequential <- isTRUE(st$sequential)
    } else if (!is.null(st$rpv) && kind == "integer" && st$n_unique > 0.3 * n_obs) {
      col$role <- "identifier-like (repeated values)"
    }
  } else if (kind %in% c("date", "datetime")) {
    col$p05 <- .meta_coarse_date(st$q[1], set$date_unit)
    col$p95 <- .meta_coarse_date(st$q[2], set$date_unit)
    if (kind == "datetime") col$has_time <- isTRUE(st$has_time)
  } else if (kind == "logical") {
    t <- st$true_n
    col$true_pct <- if (t < k || n_obs - t < k) paste0("suppressed (< ", k, " in a group)") else .meta_share(t, n_obs)
  } else if (kind %in% c("factor", "character")) {
    top_pat_share <- if (length(st$patterns)) max(st$patterns) / n_obs else 0
    many <- st$n_unique > set$max_levels
    free_text <- many && (st$median_nchar > 30 || st$n_patterns > 0.5 * n_obs)
    id_like <- !free_text && (key_like || (many && top_pat_share >= 0.9) || (many && st$n_unique > 0.5 * n_obs))
    if (free_text) {
      col$role <- "free text"
      col$median_length <- .meta_round(st$median_nchar, digits)
    } else if (id_like) {
      col$role <- if (key_like) "possible key (unique values)" else "identifier-like"
      keep <- st$patterns[st$patterns >= k]
      col$patterns <- if (length(keep)) as.list(stats::setNames(.meta_share(as.numeric(keep), n_obs), names(keep))) else "too varied to show"
    } else if (!many) {
      tab <- sort(st$values, decreasing = TRUE)
      shown <- tab[tab >= k]
      col$levels <- as.list(stats::setNames(.meta_share(as.numeric(shown), n_obs), names(shown)))
      rare <- tab[tab < k]
      if (length(rare)) col$rare_levels <- list(n_levels = length(rare), pct = .meta_share(sum(rare), n_obs))
    } else {
      top <- st$top[st$top >= k]
      col$top_levels <- as.list(stats::setNames(.meta_share(as.numeric(top), n_obs), names(top)))
      col$note <- paste(st$n_unique, "distinct values; only the most common with at least", k, "observations are named")
    }
  }
  if (!is.null(st$rpv) && grepl("identifier", col$role %||% ""))
    col$rows_per_value <- list(median = .meta_round(st$rpv[1], digits), p95 = .meta_round(st$rpv[2], digits))
  col
}

## Columns shared between tables are identifiers wherever they repeat, even
## when their own statistics did not say so.
.meta_mark_join_ids <- function(out, stats, joins, digits) {
  for (j in joins) for (tn in c(j$from, j$to)) {
    i <- which(vapply(out[[tn]]$columns, `[[`, "", "name") == j$column)
    c <- out[[tn]]$columns[[i]]; st <- stats[[tn]][[i]]
    if (grepl("key|identifier", c$role %||% "")) next
    c$role <- "identifier-like (shared with another table)"
    c[c("levels", "top_levels", "rare_levels", "note")] <- NULL
    if (!is.null(st$rpv)) c$rows_per_value <- list(median = .meta_round(st$rpv[1], digits), p95 = .meta_round(st$rpv[2], digits))
    if (c$type == "character" && is.null(c$patterns)) c$patterns <- "too varied to show"
    out[[tn]]$columns[[i]] <- c
  }
  out
}

## Printing -------------------------------------------------------------------

.meta_describe <- function(c) {
  bits <- character()
  if (!is.null(c$role)) bits <- c(bits, c$role)
  if (isTRUE(c$sequential)) bits <- c(bits, "consecutive integers")
  if (!is.null(c$rows_per_value)) bits <- c(bits, paste0("rows per value: median ", c$rows_per_value$median, ", p95 ", c$rows_per_value$p95))
  if (!is.null(c$p05) && !grepl("key|identifier", c$role %||% "")) bits <- c(bits, paste0("p5–p95 ", c$p05, "–", c$p95,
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
#' in an environment where the data may not go.
#'
#' Identifier columns keep their structure: consecutive integers stay
#' consecutive, repeated identifiers get roughly the described number of rows
#' per value (e.g. several admissions per person), and identifiers shared
#' between tables are drawn so that about the described share of values match,
#' so joins behave like they do on the real data. Other columns are generated
#' independently, so relationships between them are not reproduced.
#'
#' @param meta A `dumbr_meta` object.
#' @param n Rows per table: a single number, or a named vector with one value
#'   per table (e.g. `c(persons = 100, admissions = 300)`). Defaults to 100, or
#'   for several tables, 100 rows in the smallest table and the others scaled
#'   to keep their relative sizes.
#' @param seed Optional integer seed for reproducible output.
#' @param mark Stamp the result as dumb data, as in [dumbr()].
#' @return A data frame, or a named list of data frames when `meta` describes
#'   several tables.
#' @export
dumbr_from_meta <- function(meta, n = NULL, seed = NULL, mark = TRUE) {
  stopifnot(inherits(meta, "dumbr_meta"))
  if (!is.null(seed)) set.seed(seed)
  tabs <- meta$tables
  rows <- vapply(tabs, `[[`, 1, "rows")
  n <- if (is.null(n)) {
    if (length(tabs) == 1) c(100) else round(100 * rows / max(min(rows), 1))
  } else if (length(n) == 1) rep(n, length(tabs)) else n[names(tabs)]
  n <- stats::setNames(pmax(1, as.integer(n)), names(tabs))

  ids <- .synth_ids(meta, n)
  out <- lapply(names(tabs), function(tn) {
    t <- tabs[[tn]]
    cols <- lapply(t$columns, function(c) {
      if (!is.null(ids[[tn]][[c$name]])) ids[[tn]][[c$name]] else .synth_column(c, n[[tn]])
    })
    df <- as.data.frame(stats::setNames(cols, vapply(t$columns, `[[`, "", "name")),
                        stringsAsFactors = FALSE, check.names = FALSE)
    .dumbr_mark(df, mark, is_matrix = FALSE)
  })
  names(out) <- names(tabs)
  if (length(out) == 1) out[[1]] else out
}

.is_id_col <- function(c) !is.null(c$role) && grepl("key|identifier", c$role)

## Unique synthetic identifier values in the column's own format.
.synth_id_values <- function(c, m, offset = 0L) {
  if (m <= 0) return(if (c$type %in% c("integer", "numeric")) integer() else character())
  if (c$type %in% c("integer", "numeric")) {
    if (isTRUE(c$sequential)) return(offset + seq_len(m))
    return(offset + sample.int(max(10L * m, 1000L), m))
  }
  if (is.list(c$patterns) && length(c$patterns)) {
    pats <- names(c$patterns); prob <- unlist(c$patterns)
    v <- character()
    while (length(v) < m) {
      need <- m - length(v)
      v <- unique(c(v, vapply(sample(pats, need, replace = TRUE, prob = prob), .synth_from_pattern, "", USE.NAMES = FALSE)))
    }
    return(v[seq_len(m)])
  }
  sprintf("ID%07d", offset + seq_len(m))
}

## Spread `values` over `n` rows so each value appears at least once and the
## rest are drawn at random: the number of rows per value then has roughly the
## described median.
.synth_repeat <- function(values, n) {
  if (length(values) >= n) return(sample(values, n))
  sample(c(values, sample(values, n - length(values), replace = TRUE)))
}

.synth_ids <- function(meta, n) {
  tabs <- meta$tables
  out <- stats::setNames(lapply(tabs, function(t) list()), names(tabs))
  distinct_needed <- function(c, rows) {
    if (grepl("key", c$role %||% "")) return(rows)
    med <- c$rows_per_value$median %||% 1
    max(1L, min(rows, as.integer(round(rows / max(med, 1)))))
  }
  # identifier columns that appear in only one table
  for (tn in names(tabs)) for (c in tabs[[tn]]$columns) {
    if (!.is_id_col(c)) next
    if (any(vapply(meta$joins, function(j) j$column == c$name && tn %in% c(j$from, j$to), TRUE))) next
    vals <- .synth_id_values(c, distinct_needed(c, n[[tn]]))
    out[[tn]][[c$name]] <- .synth_repeat(vals, n[[tn]])
  }
  # shared columns: one reference table, the others draw the described share
  # of their values from it and the rest from outside it
  for (col in unique(vapply(meta$joins, `[[`, "", "column"))) {
    in_tabs <- names(tabs)[vapply(tabs, function(t) col %in% vapply(t$columns, `[[`, "", "name"), TRUE)]
    cdef <- lapply(in_tabs, function(tn) tabs[[tn]]$columns[[which(vapply(tabs[[tn]]$columns, `[[`, "", "name") == col)]])
    names(cdef) <- in_tabs
    is_key <- vapply(cdef, function(c) grepl("key", c$role %||% ""), TRUE)
    ref <- if (any(is_key)) in_tabs[is_key][1] else in_tabs[which.max(vapply(cdef, `[[`, 1, "n_unique"))]
    ref_vals <- .synth_id_values(cdef[[ref]], distinct_needed(cdef[[ref]], n[[ref]]))
    out[[ref]][[col]] <- .synth_repeat(ref_vals, n[[ref]])
    used <- length(ref_vals)
    for (tn in setdiff(in_tabs, ref)) {
      j <- Filter(function(j) j$column == col && setequal(c(j$from, j$to), c(ref, tn)), meta$joins)
      share <- if (length(j)) (if (j[[1]]$from == tn) j[[1]]$match_from_pct else j[[1]]$match_to_pct) / 100 else 1
      d <- distinct_needed(cdef[[tn]], n[[tn]])
      m <- min(length(ref_vals), round(d * share))
      outside <- .synth_id_values(cdef[[ref]], d - m, offset = used + 1000000L)
      if (!is.numeric(outside) && length(outside)) outside <- setdiff(outside, ref_vals)
      used <- used + length(outside)
      out[[tn]][[col]] <- .synth_repeat(c(sample(ref_vals, m), outside), n[[tn]])
    }
  }
  out
}

.synth_column <- function(c, n) {
  draw_missing <- function(v) {
    if (c$missing_pct > 0) v[stats::runif(n) < c$missing_pct / 100] <- NA
    v
  }
  if (identical(c$note, "all missing")) return(rep(NA, n))
  if (.is_id_col(c)) return(draw_missing(.synth_repeat(.synth_id_values(c, max(1L, n)), n)))
  v <- switch(c$type,
    integer = ,
    numeric = {
      x <- stats::runif(n, c$p05, c$p95)
      if (c$type == "integer") round(x) else signif(x, 4)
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
      if (identical(c$role, "free text")) {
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
