#' Create a dumb copy of a data file on disk
#'
#' A convenience wrapper around [dumbr()] that reads a data file, de-identifies it
#' and writes the result back out. Handy when your data lives in a file rather
#' than an in-memory object, and the building block used by [dumbr_dir()].
#'
#' The output is stamped as dumb data via [dumbr()]'s `mark` argument (a `dumb`
#' column by default), and the output file name carries a `_dumb` suffix, so
#' fake files are hard to mistake for real ones.
#'
#' Supported formats are detected from the file extension:
#' `csv`, `tsv`/`tab`, `txt` (base R); `rds` (base R); `xlsx`/`xls`
#' (requires \pkg{readxl} to read, \pkg{writexl} to write); `sav`, `dta`
#' (requires \pkg{haven}); `parquet`/`pq` (requires \pkg{nanoparquet}, or
#' \pkg{arrow} if installed).
#'
#' @param path Path to the input data file.
#' @param output Path to write the dumb file to. Defaults to the input
#'   directory with `"_dumb"` inserted before the extension. If the input
#'   format cannot be written (e.g. `xls`), the default output is a `csv`.
#' @param ... Passed on to [dumbr()] (e.g. `n`, `method`, `seed`, `sens_cols`).
#' @param format,out_format Override the auto-detected input / output format
#'   (a file extension without the dot, e.g. `"csv"`).
#' @param overwrite Overwrite `output` if it already exists. Defaults to `FALSE`.
#' @param quiet Suppress the progress message. Defaults to `FALSE`.
#'
#' @return The output path, invisibly.
#'
#' @examples
#' \dontrun{
#' dumbr_file("data/patients.csv", seed = 1, sens_cols = "ssn")
#' dumbr_file("data/survey.xlsx", output = "data/survey_dumb.csv", n = 500)
#' }
#'
#' @export
dumbr_file <- function(path, output = NULL, ..., format = NULL,
                       out_format = NULL, overwrite = FALSE, quiet = FALSE) {
  if (!file.exists(path)) stop("File not found: ", path, call. = FALSE)

  in_fmt <- tolower(format %||% .dumbr_ext(path))
  data <- .dumbr_read(path, in_fmt)

  dumb <- dumbr(data, ...)

  if (is.null(output)) {
    out_fmt <- tolower(out_format %||% (if (.dumbr_can_write(in_fmt)) in_fmt else "csv"))
    stem <- sub("\\.[^.]+$", "", path)
    output <- paste0(stem, "_dumb.", out_fmt)
  } else {
    out_fmt <- tolower(out_format %||% .dumbr_ext(output))
  }

  if (file.exists(output) && !overwrite) {
    stop("Output already exists: ", output,
         " (set overwrite = TRUE to replace).", call. = FALSE)
  }

  .dumbr_write(dumb, output, out_fmt)
  if (!quiet) message("dumbr: ", path, " -> ", output,
                      " (", nrow(dumb), " rows)")
  invisible(output)
}

`%||%` <- function(a, b) if (is.null(a)) b else a

#' File extension (lower case, without the dot).
#' @noRd
.dumbr_ext <- function(path) tolower(sub(".*\\.([^.]+)$", "\\1", basename(path)))

#' Which output formats can we write?
#' @noRd
.dumbr_can_write <- function(fmt) {
  fmt %in% c("csv", "tsv", "tab", "txt", "rds", "sav", "dta") ||
    (fmt == "xlsx" && requireNamespace("writexl", quietly = TRUE)) ||
    (fmt %in% c("parquet", "pq") && .dumbr_parquet_pkg() != "")
}

#' Which installed package can handle parquet? Prefer the light nanoparquet.
#' @noRd
.dumbr_parquet_pkg <- function() {
  if (requireNamespace("nanoparquet", quietly = TRUE)) return("nanoparquet")
  if (requireNamespace("arrow", quietly = TRUE)) return("arrow")
  ""
}

#' @noRd
.dumbr_read <- function(path, fmt) {
  need <- function(pkg) if (!requireNamespace(pkg, quietly = TRUE))
    stop("Reading .", fmt, " files needs the '", pkg,
         "' package (install.packages('", pkg, "')).", call. = FALSE)
  switch(fmt,
    csv        = utils::read.csv(path, stringsAsFactors = FALSE, check.names = FALSE),
    txt        = utils::read.csv(path, stringsAsFactors = FALSE, check.names = FALSE),
    tsv        = ,
    tab        = utils::read.delim(path, stringsAsFactors = FALSE, check.names = FALSE),
    rds        = readRDS(path),
    xlsx       = ,
    xls        = { need("readxl"); as.data.frame(readxl::read_excel(path)) },
    sav        = { need("haven");  as.data.frame(haven::read_sav(path)) },
    dta        = { need("haven");  as.data.frame(haven::read_dta(path)) },
    parquet    = ,
    pq         = .dumbr_read_parquet(path),
    stop("Unsupported input format: .", fmt, call. = FALSE)
  )
}

#' @noRd
.dumbr_read_parquet <- function(path) {
  pkg <- .dumbr_parquet_pkg()
  if (pkg == "nanoparquet") return(as.data.frame(nanoparquet::read_parquet(path)))
  if (pkg == "arrow")       return(as.data.frame(arrow::read_parquet(path)))
  stop("Reading .parquet files needs the 'nanoparquet' (or 'arrow') package ",
       "(install.packages('nanoparquet')).", call. = FALSE)
}

#' @noRd
.dumbr_write <- function(data, path, fmt) {
  need <- function(pkg) if (!requireNamespace(pkg, quietly = TRUE))
    stop("Writing .", fmt, " files needs the '", pkg,
         "' package (install.packages('", pkg, "')).", call. = FALSE)
  data <- as.data.frame(data)
  switch(fmt,
    csv        = utils::write.csv(data, path, row.names = FALSE),
    txt        = utils::write.csv(data, path, row.names = FALSE),
    tsv        = ,
    tab        = utils::write.table(data, path, sep = "\t",
                                    row.names = FALSE, quote = FALSE),
    rds        = saveRDS(data, path),
    xlsx       = { need("writexl"); writexl::write_xlsx(data, path) },
    sav        = { need("haven");   haven::write_sav(data, path) },
    dta        = { need("haven");   haven::write_dta(data, path) },
    parquet    = ,
    pq         = .dumbr_write_parquet(data, path),
    stop("Unsupported output format: .", fmt,
         " (write to csv/tsv/rds instead).", call. = FALSE)
  )
}

#' @noRd
.dumbr_write_parquet <- function(data, path) {
  pkg <- .dumbr_parquet_pkg()
  if (pkg == "nanoparquet") return(nanoparquet::write_parquet(data, path))
  if (pkg == "arrow")       return(arrow::write_parquet(data, path))
  stop("Writing .parquet files needs the 'nanoparquet' (or 'arrow') package ",
       "(install.packages('nanoparquet')).", call. = FALSE)
}
